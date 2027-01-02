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

# Cross-CLI katamari.types runtime & correlated tagged-map pipeline smoke check.
kt_fixture="(ns katamari.smoke (:require [katamari.types :as t]))
(t/def SmokeLine [:map {:closed true} [:sku :string] [:qty [:int {:min 1}]]])
(defn smoke-event [x]
  (if (string? x)
    {:kind :label :value x}
    {:kind :sample :value (bit-and (long x) 1023)}))
(defn smoke-label? [e] (= :label (:kind e)))
(defn smoke-label-lengths [xs]
  (->> xs (mapv smoke-event) (filterv smoke-label?) (mapv (fn [e] (count (:value e))))))
[t/version
 (t/valid? SmokeLine {:sku \"A\" :qty 2})
 (t/valid? SmokeLine {:sku \"A\" :qty 0})
 (= {:sku \"B\" :qty 1} (t/validate! SmokeLine {:sku \"B\" :qty 1}))
 (smoke-label-lengths [42 \"one\" \"xy\" -1 \"\"])]"
check_eval target/blood-jolt/jolt "$kt_fixture" '["0.1.0" true false true [3 2 0]]'
check_eval light-cljs/target/light-cljs "$kt_fixture" '["0.1.0" true false true [3 2 0]]'
echo "Katamari reader and runtime smoke checks passed"

# An unchanged build can reuse JavaScript without losing a diagnostic. A
# source edit must invalidate both the warning and the emitted program.
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/demo"
cat > "$work/demo/replay.cljs" <<'CLJS'
(ns demo.replay)
(defn make-invoke [] {:op :invoke :argv ["a" "b"]})
(defn read-args [n] (if (= :invoke (:op n)) (count (:args n)) 0))
(js/console.log (pr-str (read-args (make-invoke))))
CLJS
release_replay() {
  light-cljs/target/light-cljs release --entry demo.replay --source-paths "$work" \
    --cache-dir "$work/cache" --stats > "$work/$1.js" 2> "$work/$1.log"
  sed '/^light-cljs-stats/,$d' "$work/$1.log" > "$work/$1.warnings"
}
release_replay cold
release_replay warm
grep -q 'ProducerConsumerMismatch.*demo.replay:3:' "$work/cold.warnings"
grep -q '^cache.output.reused 1$' "$work/warm.log"
cmp "$work/cold.warnings" "$work/warm.warnings"
cmp "$work/cold.js" "$work/warm.js"

# Both cold and cached releases report diagnostics before attempting output.
release_dir() {
  light-cljs/target/light-cljs release --entry demo.replay --source-paths "$work" \
    --out-dir "$work/out" "$@"
}
release_dir --cache-dir "$work/cache" 2> "$work/prime.log"
mv "$work/out" "$work/saved"
touch "$work/out"
if release_dir --cache-dir "$work/cache" 2> "$work/cached-error.log"; then exit 1; fi
if release_dir --no-cache 2> "$work/cold-error.log"; then exit 1; fi
grep -q 'ProducerConsumerMismatch.*demo.replay:3:' "$work/cold-error.log"
cmp "$work/cold-error.log" "$work/cached-error.log"

sed 's/:argv/:args/' "$work/demo/replay.cljs" > "$work/fixed.cljs"
mv "$work/fixed.cljs" "$work/demo/replay.cljs"
release_replay fixed
test ! -s "$work/fixed.warnings"
test "$(node "$work/fixed.js")" = 2

# An unchanged signed program can reuse its complete result. A metadata-only
# edit must recheck the signature, even after a successful cached release.
cat > "$work/demo/replay.cljs" <<'CLJS'
(ns demo.replay (:require [katamari.types :as t]))
(defn label {::t/sig [:-> :string :string]} [s] s)
(defn make-invoke [] {:op :invoke :argv ["a" "b"]})
(defn read-args [n] (if (= :invoke (:op n)) (count (:args n)) 0))
(js/console.log (label "checked") (pr-str (read-args (make-invoke))))
CLJS
release_replay signed
release_replay signed-warm
grep -q 'ProducerConsumerMismatch.*demo.replay:4:' "$work/signed.warnings"
grep -q '^cache.output.reused 1$' "$work/signed-warm.log"
cmp "$work/signed.warnings" "$work/signed-warm.warnings"
cmp "$work/signed.js" "$work/signed-warm.js"
test "$(node "$work/signed-warm.js")" = 'checked 0'
sed 's/:string :string/:string :int/' "$work/demo/replay.cljs" > "$work/bad.cljs"
mv "$work/bad.cljs" "$work/demo/replay.cljs"
for attempt in first retry; do
  if light-cljs/target/light-cljs release --entry demo.replay --source-paths "$work" \
    --cache-dir "$work/cache" --stats > "$work/$attempt.js" 2> "$work/$attempt.log"; then exit 1; fi
  grep -q 'ContractMismatch.*label' "$work/$attempt.log"
  test ! -s "$work/$attempt.js"
done
echo "Katamari output cache and warning replay checks passed"
