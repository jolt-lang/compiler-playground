#!/usr/bin/env bash
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"

# On GitHub Actions, reuse Blood on PATH when installed by the workflow job;
# otherwise install the pinned toolchain locally for this gate. Developers
# running make bloodlint locally use the Blood installation on PATH.
if [[ ${GITHUB_ACTIONS:-} == true ]] && ! command -v blood >/dev/null 2>&1; then
  dir=$(mktemp -d "${RUNNER_TEMP:-/tmp}/blood-lint.XXXXXXXX")
  "$root/ci/install-blood.sh" --no-github-path "$dir"
  export PATH="$dir:$PATH"
fi

blood --version
blood pkg fetch
blood check --all-errors

# Blood exits successfully on advice. Require zero findings in project sources,
# including tests, without linting the fetched verify package.
blood --frozen --json lint blood-jolt/src/ katamari/prims/src/ katamari/syntax/src/ katamari/types/src/ \
  light-cljs/src/ light-cljs/cli/src/ light-cljs/playground/wasm/src/ \
  light-cljs/scripter/wasm/src/ | jq --unbuffered -ser '
  if length != 1 then error("expected one Blood lint report") else .[0] end |
  if .count == 0 and .errors == 0 and .warnings == 0 and .advice == 0 and .findings == []
  then "ok: 0 lint findings"
  else
    (.findings[]? |
      (if .span.file then "\(.span.file):\(.span.line):\(.span.col)" else .def_name end) as $where |
      "\($where): \(.severity) [\(.rule)] \(.message)"),
    ((.message // "Blood lint failed (errors=\(.errors), warnings=\(.warnings), advice=\(.advice))") + "\n" | halt_error(1))
  end'
