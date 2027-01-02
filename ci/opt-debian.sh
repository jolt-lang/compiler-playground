#!/usr/bin/env bash
set -euo pipefail

# Native Linux x86-64 optimizing compiler verification & smoke gate.
# Usage: ci/opt-debian.sh [--skip-lint-build]

root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"

skip_lint_build=false
while [[ $# -gt 0 ]]; do
  case "$1" in
    --skip-lint-build)
      skip_lint_build=true
      shift
      ;;
    *)
      echo "unknown option: $1" >&2
      exit 2
      ;;
  esac
done

echo "=== opt-debian: host ==="
uname -sm

if [[ "$skip_lint_build" == false ]]; then
  echo "=== opt-debian: lint ==="
  make bloodlint
fi

echo "=== opt-debian: opt_ & jolt_jit_ release tests ==="
(
  cd "$root"
  blood pkg fetch
  blood test blood-jolt/src/ -k opt_ --release --timeout 60
  blood test blood-jolt/src/ -k jolt_jit_ --release --timeout 60
)

if [[ "$skip_lint_build" == false ]]; then
  echo "=== opt-debian: release build ==="
  make bloodbuild
fi

jolt_bin="$root/target/blood-jolt/jolt"
if [[ ! -x "$jolt_bin" ]]; then
  echo "ERROR: expected release binary at $jolt_bin" >&2
  exit 1
fi

echo "=== opt-debian: native x86-64 opt-spike parity & OptStats ==="
tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/opt-debian.XXXXXXXX")
trap 'rm -rf "$tmp_dir"' EXIT

(
  cd "$root/benchmarks/opt-spike"
  "$jolt_bin" run --no-tier2 -m kernels >"$tmp_dir/run.out" 2>"$tmp_dir/run.err"
  "$jolt_bin" compile --stats --require-native -m kernels >"$tmp_dir/comp.out" 2>"$tmp_dir/comp.err"
)

echo "--- compile stderr (OptStats) ---"
cat "$tmp_dir/comp.err"
echo "--- compile stdout ---"
cat "$tmp_dir/comp.out"

grep -q "^opt stats: regions=[1-9]" "$tmp_dir/comp.err" || {
  echo "ERROR: missing or zero compiled regions in OptStats" >&2
  exit 1
}

awk -F'|' '/^OPTBENCH\|/ { print $2 "|" $5 }' "$tmp_dir/run.out" >"$tmp_dir/run.chk"
awk -F'|' '/^OPTBENCH\|/ { print $2 "|" $5 }' "$tmp_dir/comp.out" >"$tmp_dir/comp.chk"

row_count=$(wc -l <"$tmp_dir/comp.chk" | tr -d ' ')
if [[ "$row_count" -ne 7 ]]; then
  echo "ERROR: expected 7 OPTBENCH rows, got $row_count" >&2
  exit 1
fi

if ! diff -u "$tmp_dir/run.chk" "$tmp_dir/comp.chk"; then
  echo "ERROR: checksum mismatch between jolt run --no-tier2 and jolt compile --require-native" >&2
  exit 1
fi

echo "=== opt-debian: ok (7/7 kernels native parity verified) ==="
