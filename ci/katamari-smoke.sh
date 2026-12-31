#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

check_eval() {
  local binary=$1 source=$2 expected=$3 actual
  actual=$("$binary" -e "$source")
  if [[ $actual != "$expected" ]]; then
    printf '%s produced %s, expected %s\n' "$binary" "$actual" "$expected" >&2
    exit 1
  fi
}

fixture=$(cat ci/katamari.cljc)
check_eval target/blood-jolt/jolt "$fixture" '[:jolt :clj :shared :first 2 false true]'
check_eval light-cljs/target/light-cljs "$fixture" '[:lcljs :cljs :shared :first 2 true true]'

# The incremental reader must select the same feature during parsing,
# semantic reading and Jolt's digit-separator retry.
check_eval target/blood-jolt/jolt '[
  (read-string {:features #{:app/fast}} "#?(:fast :wrong :app/fast :ok :else :wrong)")
  (read-string {:features #{}} "#?(:jolt :wrong :default :ok)")
  (read-string {:features #{:custom}} "#?(:custom 1_000_000 :else 0)")
  (read-string {:features #{:custom}} "#?(:custom 0xFF_FF :else 0)")
  #?(:cljs #?(:else 0) :clj 42)]' '[:ok :ok 1000000 65535 42]'
echo "Katamari reader and runtime smoke checks passed"
