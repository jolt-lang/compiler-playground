#!/bin/sh
# aot-ir-cache smoke: verify single-file binary IR caching (.jirc) on Run 1
# and immediate warm hits on Run 2, including invalidation, env/resource reads,
# data readers, *file*/*source-path*, corrupt-file recovery, read-only cache,
# refer-replacement warnings, :reload, and Tier-0 tier-up.
set -e

pass=0
fails=0
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
jolt="${JOLT_BIN:-$root/target/release/jolt}"
cache="$(mktemp -d)"
tmp="$(cd "$(mktemp -d)" && pwd -P)"
trap 'chmod -R u+w "$cache" "$tmp" 2>/dev/null || true; rm -rf "$cache" "$tmp"' EXIT

ok()  { echo "PASS: $1"; pass=$((pass+1)); }
bad() { echo "FAIL: $1"; [ -s "$tmp/log" ] && sed 's/^/    /' "$tmp/log" | tail -20; fails=$((fails+1)); }

# --- Project 1: macro + util + main + inert leaf -----------------------------
mkdir -p "$tmp/p1/src/ic"
cat > "$tmp/p1/src/ic/macros.clj" <<'EOF'
(ns ic.macros)
(defmacro twice [x] `(* 2 ~x))
EOF
cat > "$tmp/p1/src/ic/leaf.clj" <<'EOF'
(ns ic.leaf)
(defn add1 [x] (+ x 1))
EOF
cat > "$tmp/p1/src/ic/util.clj" <<'EOF'
(ns ic.util (:require [ic.macros :refer [twice]] [ic.leaf :as leaf]))
(defn f [n] (twice (leaf/add1 n)))
EOF
cat > "$tmp/p1/src/ic/main.clj" <<'EOF'
(ns ic.main (:require [ic.util :as u]))
(def my-file *file*)
(defn run [] (u/f 20))
EOF
echo '{:paths ["src"]}' > "$tmp/p1/deps.edn"

p1_expr='(require (quote ic.main)) (println (ic.main/run))'
run_p1() {
  (cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_DEBUG=1 \
     JOLT_QUIET=1 "$jolt" -e "$p1_expr" 2>"$tmp/log") || true
}
cnt() { find "$cache" -name "*.$1" | wc -l | tr -d ' '; }
logged() { grep -c "\[jolt.aot\] $1 ic\." "$tmp/log" || true; }

# (a) Run 1 writes 1 .jirc per ns, 0 .so/.scm/.t0/.deps
out="$(run_p1)"
if [ "$out" = 42 ] && [ "$(logged miss-ir)" = 4 ] && [ "$(logged cached-ir)" = 4 ] \
   && [ "$(cnt jirc)" = 4 ] && [ "$(cnt so)" = 0 ] && [ "$(cnt scm)" = 0 ] \
   && [ "$(cnt t0)" = 0 ] && [ "$(cnt deps)" = 0 ]; then
  ok "(a) Run 1 writes single .jirc per ns (no .so/.scm/.t0/.deps)"
else
  bad "(a) out=$out miss-ir=$(logged miss-ir) cached-ir=$(logged cached-ir) jirc=$(cnt jirc) so=$(cnt so) t0=$(cnt t0) deps=$(cnt deps)"
fi

# (b) Run 2 hits all 4 namespaces immediately
out="$(run_p1)"
if [ "$out" = 42 ] && [ "$(logged hit-ir)" = 4 ] && [ "$(logged miss-ir)" = 0 ]; then
  ok "(b) Run 2 hits 4/4 .jirc immediately"
else
  bad "(b) out=$out hit-ir=$(logged hit-ir) miss-ir=$(logged miss-ir)"
fi

# (c) Editing inert leaf body (same surface) invalidates ONLY leaf; consumers hit!
sleep 1
cat > "$tmp/p1/src/ic/leaf.clj" <<'EOF'
(ns ic.leaf)
(defn add1 [x] (+ x 2))
EOF
out="$(run_p1)"
if [ "$out" = 44 ] && [ "$(logged hit-ir)" = 3 ] && [ "$(logged miss-ir)" = 1 ]; then
  ok "(c) inert leaf edit invalidates only leaf (3 hits, 1 miss, out=44)"
else
  bad "(c) out=$out hit-ir=$(logged hit-ir) miss-ir=$(logged miss-ir)"
fi

# (d) Editing macro invalidates macro + util (and main if relevant), updates expansion
sleep 1
cat > "$tmp/p1/src/ic/macros.clj" <<'EOF'
(ns ic.macros)
(defmacro twice [x] `(* 3 ~x))
EOF
out="$(run_p1)"
if [ "$out" = 66 ] && [ "$(logged miss-ir)" -ge 2 ]; then
  ok "(d) macro edit invalidates consumers and reflects new expansion (out=66)"
else
  bad "(d) out=$out hit-ir=$(logged hit-ir) miss-ir=$(logged miss-ir)"
fi

# (e) Corrupt/truncated .jirc recovers cleanly and next run hits again
f_jirc="$(find "$cache" -name '*ic.main*.jirc' | head -1)"
printf 'JOLTIR01corrupt' > "$f_jirc"
out="$(run_p1)"
if [ "$out" = 66 ] && grep -q "corrupt ir-cache\|miss-ir ic.main" "$tmp/log"; then
  out2="$(run_p1)"
  if [ "$out2" = 66 ] && [ "$(logged hit-ir)" = 4 ]; then
    ok "(e) corrupt .jirc recovers cleanly and repopulates valid cache"
  else
    bad "(e) second run after recovery: out2=$out2 hit-ir=$(logged hit-ir)"
  fi
else
  bad "(e) corrupt recovery failed: out=$out"
fi

# (f) *file* inside .jirc-cached namespace names its own file, not the requirer
out="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 \
       "$jolt" -e '(require (quote ic.main)) (println ic.main/my-file)' 2>"$tmp/log" || true)"
case "$out" in
  *ic/main.clj) ok "(f) *file* preserved on .jirc hit ($out)" ;;
  *) bad "(f) wrong *file* on .jirc hit: '$out'" ;;
esac

# (g) Env var read in macro: PROBE=one / two / unset / back-to-one hits!
mkdir -p "$tmp/p2/src/ep"
cat > "$tmp/p2/src/ep/envns.clj" <<'EOF'
(ns ep.envns)
(defmacro probe-env [] (or (System/getenv "PROBE") "unset"))
(defn expanded [] (probe-env))
EOF
cat > "$tmp/p2/src/ep/user.clj" <<'EOF'
(ns ep.user (:require [ep.envns :as e]))
(defn via [] (e/expanded))
EOF
echo '{:paths ["src"]}' > "$tmp/p2/deps.edn"
c2="$(mktemp -d)"
run_env() {
  pr="$1"
  (cd "$tmp/p2"
   if [ "$pr" = "-" ]; then unset PROBE; else PROBE="$pr"; export PROBE; fi
   JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c2" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e '(require (quote ep.user)) (println (ep.user/via))' 2>"$tmp/log") || true
}
o1="$(run_env one)"
o2="$(run_env two)"
o3="$(run_env -)"
o4="$(run_env one)"
h4="$(grep -c '\[jolt.aot\] hit-ir ep\.envns' "$tmp/log" || true)"
o5="$(run_env two)"
h5="$(grep -c '\[jolt.aot\] hit-ir ep\.envns' "$tmp/log" || true)"
rm -rf "$c2"
if [ "$o1" = one ] && [ "$o2" = two ] && [ "$o3" = unset ] && [ "$o4" = one ] \
   && [ "$h4" = 1 ] && [ "$o5" = two ] && [ "$h5" = 1 ]; then
  ok "(g) env-var macro invalidates per value and hits both variants on toggle"
else
  bad "(g) o1=$o1 o2=$o2 o3=$o3 o4=$o4 h4=$h4 o5=$o5 h5=$h5"
fi

# (h) Read-only cache directory fails gracefully without error
ro="$(mktemp -d)"
chmod 555 "$ro"
out="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$ro" JOLT_QUIET=1 \
       "$jolt" -e "$p1_expr" 2>"$tmp/log" || true)"
chmod 755 "$ro"; rm -rf "$ro"
if [ "$out" = 66 ]; then
  ok "(h) read-only cache dir falls back cleanly (out=66)"
else
  bad "(h) read-only cache failed: out='$out'"
fi

# (i) Refer-replacement warning replays on .jirc hit
mkdir -p "$tmp/p3/src/rw"
cat > "$tmp/p3/src/rw/core.clj" <<'EOF'
(ns rw.core)
(defn map [x] (+ x 1))
EOF
echo '{:paths ["src"]}' > "$tmp/p3/deps.edn"
c3="$(mktemp -d)"
w1="$(cd "$tmp/p3" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c3" JOLT_QUIET=1 "$jolt" -e '(require (quote rw.core)) (println (rw.core/map 9))' 2>&1 || true)"
w2="$(cd "$tmp/p3" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c3" JOLT_QUIET=1 "$jolt" -e '(require (quote rw.core)) (println (rw.core/map 9))' 2>&1 || true)"
rm -rf "$c3"
if echo "$w1" | grep -q "WARNING: map already refers" \
   && echo "$w2" | grep -q "WARNING: map already refers" \
   && echo "$w2" | grep -q "^10$"; then
  ok "(i) refer-replacement warning replays identically on .jirc hit"
else
  bad "(i) w1='$w1' w2='$w2'"
fi

# (j) Hot-function Tier-0 tier-up still works after loading from .jirc
out="$(cd "$tmp/p1" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$cache" JOLT_QUIET=1 \
       "$jolt" -e '(require (quote ic.main)) (println (reduce + (map (fn [_] (ic.main/run)) (range 3000))))' 2>"$tmp/log" || true)"
if [ "$out" = 198000 ]; then
  ok "(j) hot function loaded from .jirc executes & tiers up accurately (198000)"
else
  bad "(j) hot function failed: out='$out'"
fi

# (k) Mixed unforced defs and top-level anonymous fns round-trip cleanly via .jirc
mkdir -p "$tmp/p4/src/nf"
cat > "$tmp/p4/src/nf/core.clj" <<'EOF'
(ns nf.core)
(def base-a 10)
(def base-b 20)
(def fns (atom []))
(swap! fns conj (fn [x] (+ x base-a)))
(swap! fns conj (fn [x] (+ x base-b)))
(defn run [] (mapv (fn [f] (f 5)) @fns))
EOF
echo '{:paths ["src"]}' > "$tmp/p4/deps.edn"
c4="$(mktemp -d)"
nf1="$(cd "$tmp/p4" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c4" JOLT_DEBUG=1 JOLT_QUIET=1 \
       "$jolt" -e '(require (quote nf.core)) (println (nf.core/run))' 2>"$tmp/log" || true)"
m1="$(grep -c '\[jolt.aot\] cached-ir nf\.core' "$tmp/log" || true)"
nf2="$(cd "$tmp/p4" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c4" JOLT_DEBUG=1 JOLT_QUIET=1 \
       "$jolt" -e '(require (quote nf.core)) (println (nf.core/run))' 2>"$tmp/log" || true)"
h2="$(grep -c '\[jolt.aot\] hit-ir nf\.core' "$tmp/log" || true)"
rm -rf "$c4"
if [ "$nf1" = "[15 25]" ] && [ "$m1" = 1 ] && [ "$nf2" = "[15 25]" ] && [ "$h2" = 1 ]; then
  ok "(k) mixed unforced defs + top-level anon fns round-trip cleanly via .jirc"
else
  bad "(k) nf1='$nf1' m1=$m1 nf2='$nf2' h2=$h2"
fi

# (l) Failed .jirc replay after runtime eval undoes defs AND bumps resolve epoch
mkdir -p "$tmp/p5/src/undo"
cat > "$tmp/p5/src/undo/core.clj" <<'EOF'
(in-ns 'undo.core)
(clojure.core/swap! user/log clojure.core/conj (update {:a 1} :a inc))
(clojure.core/defn update [x] [:shadow x])
(clojure.core/eval (clojure.core/read-string "(update 1)"))
(clojure.core/when-let [t (clojure.core/find-var 'user/trip)]
  (clojure.core/when @@t
    (clojure.core/reset! @t false)
    (throw (clojure.core/ex-info "boom" {}))))
EOF
echo '{:paths ["src"]}' > "$tmp/p5/deps.edn"
c5="$(mktemp -d)"
u1="$(cd "$tmp/p5" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c5" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e '(def log (atom [])) (in-ns (quote undo.core)) (clojure.core/require (quote undo.core)) (clojure.core/println @user/log)' 2>"$tmp/log" || true)"
u2="$(cd "$tmp/p5" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c5" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e '(def log (atom [])) (def trip (atom true)) (in-ns (quote undo.core)) (clojure.core/require (quote undo.core)) (clojure.core/println @user/log)' 2>"$tmp/log.u2" || true)"
u2_hit="$(grep -c '\[jolt.aot\] hit-ir undo\.core' "$tmp/log.u2" || true)"
u2_rec="$(grep -c '\[jolt.aot\] corrupt ir-cache for undo\.core, recompiling' "$tmp/log.u2" || true)"
u3="$(cd "$tmp/p5" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c5" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e '(def log (atom [])) (in-ns (quote undo.core)) (clojure.core/require (quote undo.core)) (clojure.core/println @user/log)' 2>"$tmp/log" || true)"
u3_hit="$(grep -c '\[jolt.aot\] hit-ir undo\.core' "$tmp/log" || true)"
rm -rf "$c5"
if [ "$u1" = "[{:a 2}]" ] && [ "$u2" = "[{:a 2} {:a 2}]" ] \
   && [ "$u2_hit" = 1 ] && [ "$u2_rec" = 1 ] \
   && [ "$u3" = "[{:a 2}]" ] && [ "$u3_hit" = 1 ]; then
  ok "(l) failed .jirc replay after runtime eval invalidates resolve cache on undo"
else
  [ "$u2" != "[{:a 2} {:a 2}]" ] && cp "$tmp/log.u2" "$tmp/log"
  bad "(l) u1='$u1' u2='$u2' u2_hit=$u2_hit u2_rec=$u2_rec u3='$u3' u3_hit=$u3_hit"
fi

# (m) .jirc fallback promotion: Tier-0-punted and unserializable-IR namespaces
# write .t0 on Run 1, promote to .so on Run 2, and hit .so on Run 3 (0 miss-ir)
# while normal .jirc deps and consumers hit .jirc across Runs 2 and 3.
mkdir -p "$tmp/p6/src/fb"
cat > "$tmp/p6/src/fb/dep.clj" <<'EOF'
(ns fb.dep)
(def k :a)
EOF
cat > "$tmp/p6/src/fb/unser.clj" <<'EOF'
(ns fb.unser (:require [fb.dep :as d]))
(defmacro emit-sm [] (list 'quote (sorted-map :a 1)))
(def sm (emit-sm))
(defn get-a [] (get sm d/k))
EOF
cat > "$tmp/p6/src/fb/rec.clj" <<'EOF'
(ns fb.rec (:require [fb.dep :as d]))
(defrecord Box [v])
(defmacro emit-box [] (list 'quote (->Box 42)))
(def b (emit-box))
(defn get-v [] (:v b))
EOF
cat > "$tmp/p6/src/fb/main.clj" <<'EOF'
(ns fb.main (:require [fb.unser :as u] [fb.rec :as r]))
(defn run [] [(u/get-a) (r/get-v)])
EOF
echo '{:paths ["src"]}' > "$tmp/p6/deps.edn"
c6="$(mktemp -d)"
run_fb() {
  (cd "$tmp/p6" && JOLT_AOT_CACHE=1 JOLT_AOT_ASYNC=0 JOLT_CACHE_DIR="$c6" \
     JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" \
     -e '(require (quote fb.main)) (println (fb.main/run))' 2>"$tmp/log") || true
}
fb1="$(run_fb)"
fb1_mir="$(grep -c '\[jolt.aot\] miss-ir fb\.' "$tmp/log" || true)"
fb1_cir="$(grep -c '\[jolt.aot\] cached-ir fb\.' "$tmp/log" || true)"
fb1_irf="$(grep -c '\[jolt.aot\] ir-fallback fb\.rec' "$tmp/log" || true)"
fb1_irfu="$(grep -c '\[jolt.aot\] ir-fallback fb\.unser' "$tmp/log" || true)"
fb1_t0="$(find "$c6" -name '*.t0' | wc -l | tr -d ' ')"
fb1_so="$(find "$c6" -name '*.so' | wc -l | tr -d ' ')"
fb1_jirc="$(find "$c6" -name '*.jirc' | wc -l | tr -d ' ')"
fb2="$(run_fb)"
fb2_hir="$(grep -c '\[jolt.aot\] hit-ir fb\.' "$tmp/log" || true)"
fb2_m="$(grep -c '\[jolt.aot\] miss fb\.' "$tmp/log" || true)"
fb2_mir="$(grep -c '\[jolt.aot\] miss-ir fb\.' "$tmp/log" || true)"
fb2_so="$(find "$c6" -name '*.so' | wc -l | tr -d ' ')"
fb3="$(run_fb)"
fb3_hir="$(grep -c '\[jolt.aot\] hit-ir fb\.' "$tmp/log" || true)"
fb3_hit="$(grep -c '\[jolt.aot\] hit fb\.' "$tmp/log" || true)"
fb3_mir="$(grep -c '\[jolt.aot\] miss-ir fb\.' "$tmp/log" || true)"
fb3_m="$(grep -c '\[jolt.aot\] miss fb\.' "$tmp/log" || true)"
rm -rf "$c6"
if [ "$fb1" = "[1 42]" ] && [ "$fb1_mir" = 4 ] && [ "$fb1_cir" = 2 ] \
   && [ "$fb1_irf" = 1 ] && [ "$fb1_irfu" = 0 ] \
   && [ "$fb1_t0" = 2 ] && [ "$fb1_so" = 0 ] && [ "$fb1_jirc" = 2 ] \
   && [ "$fb2" = "[1 42]" ] && [ "$fb2_hir" = 2 ] && [ "$fb2_m" = 2 ] \
   && [ "$fb2_mir" = 0 ] && [ "$fb2_so" = 2 ] \
   && [ "$fb3" = "[1 42]" ] && [ "$fb3_hir" = 2 ] && [ "$fb3_hit" = 2 ] \
   && [ "$fb3_mir" = 0 ] && [ "$fb3_m" = 0 ]; then
  ok "(m) .jirc fallback promotes punted and unserializable namespaces to .so"
else
  bad "(m) fb1='$fb1'(mir=$fb1_mir cir=$fb1_cir irf=$fb1_irf irfu=$fb1_irfu t0=$fb1_t0 so=$fb1_so jirc=$fb1_jirc) fb2='$fb2'(hir=$fb2_hir m=$fb2_m mir=$fb2_mir so=$fb2_so) fb3='$fb3'(hir=$fb3_hir hit=$fb3_hit mir=$fb3_mir m=$fb3_m)"
fi

# (n) Compile-time resource reads (io/resource / slurp) + invalidation on edit/add
mkdir -p "$tmp/p_res/src/res" "$tmp/p_res/resources" "$tmp/c_res"
echo '{:paths ["src" "resources"]}' > "$tmp/p_res/deps.edn"
printf 'r1' > "$tmp/p_res/resources/msg.txt"
printf 'e1' > "$tmp/p_res/extra.txt"
cat > "$tmp/p_res/src/res/core.clj" <<'EOF'
(ns res.core (:require [clojure.java.io :as io]))
(defmacro embed-res [] (slurp (io/resource "msg.txt")))
(defmacro embed-opt [] (if-let [u (io/resource "opt.txt")] (slurp u) "none"))
(defmacro embed-path [] (slurp "extra.txt"))
(defn run [] [(embed-res) (embed-opt) (embed-path)])
EOF
c_res="$tmp/c_res"
run_res() {
  (cd "$tmp/p_res" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_res" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e '(require (quote res.core)) (prn (res.core/run))' 2>"$tmp/log") || true
}
n1="$(run_res)"; n1_c="$(grep -c '\[jolt.aot\] cached-ir res\.core' "$tmp/log" || true)"
n1_so="$(find "$c_res" -name '*.so' | wc -l | tr -d ' ')"
n2="$(run_res)"; n2_h="$(grep -c '\[jolt.aot\] hit-ir res\.core' "$tmp/log" || true)"
sleep 1
printf 'r2' > "$tmp/p_res/resources/msg.txt"
n3="$(run_res)"; n3_m="$(grep -c '\[jolt.aot\] miss-ir res\.core' "$tmp/log" || true)"
n4="$(run_res)"; n4_h="$(grep -c '\[jolt.aot\] hit-ir res\.core' "$tmp/log" || true)"
sleep 1
printf 'appeared' > "$tmp/p_res/resources/opt.txt"
n5="$(run_res)"; n5_m="$(grep -c '\[jolt.aot\] miss-ir res\.core' "$tmp/log" || true)"
sleep 1
printf 'e2' > "$tmp/p_res/extra.txt"
n6="$(run_res)"; n6_m="$(grep -c '\[jolt.aot\] miss-ir res\.core' "$tmp/log" || true)"
n7="$(run_res)"; n7_h="$(grep -c '\[jolt.aot\] hit-ir res\.core' "$tmp/log" || true)"
if [ "$n1" = '["r1" "none" "e1"]' ] && [ "$n1_c" = 1 ] && [ "$n1_so" = 0 ] \
   && [ "$n2" = '["r1" "none" "e1"]' ] && [ "$n2_h" = 1 ] \
   && [ "$n3" = '["r2" "none" "e1"]' ] && [ "$n3_m" = 1 ] \
   && [ "$n4" = '["r2" "none" "e1"]' ] && [ "$n4_h" = 1 ] \
   && [ "$n5" = '["r2" "appeared" "e1"]' ] && [ "$n5_m" = 1 ] \
   && [ "$n6" = '["r2" "appeared" "e2"]' ] && [ "$n6_m" = 1 ] \
   && [ "$n7" = '["r2" "appeared" "e2"]' ] && [ "$n7_h" = 1 ]; then
  ok "(n) compile-time resource/slurp reads invalidate .jirc on edit and add"
else
  bad "(n) n1='$n1'(c=$n1_c,so=$n1_so) n2='$n2'(h=$n2_h) n3='$n3'(m=$n3_m) n4='$n4'(h=$n4_h) n5='$n5'(m=$n5_m) n6='$n6'(m=$n6_m) n7='$n7'(h=$n7_h)"
fi

# (o) data_readers.clj reader namespace and map edits invalidate untouched consumer
mkdir -p "$tmp/p_dr/src/dr" "$tmp/c_dr"
echo '{:paths ["src"]}' > "$tmp/p_dr/deps.edn"
printf '{dr/tag dr.readers/read-tag}\n' > "$tmp/p_dr/src/data_readers.clj"
cat > "$tmp/p_dr/src/dr/readers.clj" <<'EOF'
(ns dr.readers)
(defn read-tag [x] (str "v1:" x))
(defn read-tag2 [x] (str "alt:" x))
EOF
cat > "$tmp/p_dr/src/dr/core.clj" <<'EOF'
(ns dr.core)
(defn run [] #dr/tag "hi")
EOF
c_dr="$tmp/c_dr"
run_dr() {
  (cd "$tmp/p_dr" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_dr" JOLT_DEBUG=1 JOLT_QUIET=1 \
     "$jolt" -e '(require (quote dr.core)) (println (dr.core/run))' 2>"$tmp/log") || true
}
o1="$(run_dr)"
o1_c="$(grep -c '\[jolt.aot\] cached-ir dr\.' "$tmp/log" || true)"
o1_so="$(find "$c_dr" -name '*.so' | wc -l | tr -d ' ')"
o2="$(run_dr)"
o2_h="$(grep -c '\[jolt.aot\] hit-ir dr\.' "$tmp/log" || true)"
o2_m="$(grep -c '\[jolt.aot\] miss-ir dr\.' "$tmp/log" || true)"
sleep 1
cat > "$tmp/p_dr/src/dr/readers.clj" <<'EOF'
(ns dr.readers)
(defn read-tag [x] (str "v2:" x))
(defn read-tag2 [x] (str "alt:" x))
EOF
o3="$(run_dr)"
o3_mr="$(grep -c '\[jolt.aot\] miss-ir dr\.readers' "$tmp/log" || true)"
o3_mc="$(grep -c '\[jolt.aot\] miss-ir dr\.core' "$tmp/log" || true)"
o4="$(run_dr)"
o4_h="$(grep -c '\[jolt.aot\] hit-ir dr\.' "$tmp/log" || true)"
o4_m="$(grep -c '\[jolt.aot\] miss-ir dr\.' "$tmp/log" || true)"
sleep 1
printf '{dr/tag dr.readers/read-tag2}\n' > "$tmp/p_dr/src/data_readers.clj"
o5="$(run_dr)"
o5_mc="$(grep -c '\[jolt.aot\] miss-ir dr\.core' "$tmp/log" || true)"
if [ "$o1" = "v1:hi" ] && [ "$o1_c" = 2 ] && [ "$o1_so" = 0 ] \
   && [ "$o2" = "v1:hi" ] && [ "$o2_h" = 2 ] && [ "$o2_m" = 0 ] \
   && [ "$o3" = "v2:hi" ] && [ "$o3_mr" = 1 ] && [ "$o3_mc" = 1 ] \
   && [ "$o4" = "v2:hi" ] && [ "$o4_h" = 2 ] && [ "$o4_m" = 0 ] \
   && [ "$o5" = "alt:hi" ] && [ "$o5_mc" = 1 ]; then
  ok "(o) data_readers.clj reader ns and map edits invalidate consumer .jirc (v1:hi -> v2:hi -> alt:hi)"
else
  bad "(o) o1='$o1'(c=$o1_c,so=$o1_so) o2='$o2'(h=$o2_h,m=$o2_m) o3='$o3'(mr=$o3_mr,mc=$o3_mc) o4='$o4'(h=$o4_h,m=$o4_m) o5='$o5'(mc=$o5_mc)"
fi

# (p) var-def-ordinal replay parity on .jirc warm hit
mkdir -p "$tmp/p_ord/src/ord" "$tmp/c_ord"
echo '{:paths ["src"]}' > "$tmp/p_ord/deps.edn"
cat > "$tmp/p_ord/src/ord/core.clj" <<'EOF'
(ns ord.core)
(def a 1)
(def b 2)
(def c 3)
(defn vals-sum [] (+ a b c))
EOF
c_ord="$tmp/c_ord"
ord_expr='(require (quote ord.core)) (let [ords (jolt.host/scheme-eval-string "(let ((f (find-ns-file \"ord.core\"))) (jolt-vector (parameterize ((rdr-source-file f)) (jolt-vector (var-def-ordinal \"ord.core\" \"a\") (var-def-ordinal \"ord.core\" \"b\") (var-def-ordinal \"ord.core\" \"c\") (var-def-ordinal \"ord.core\" \"vals-sum\"))) (parameterize ((rdr-source-file \"/other/file.clj\")) (var-def-ordinal \"ord.core\" \"a\"))))")] (println (first ords) (second ords) (ord.core/vals-sum)))'
p0="$(cd "$tmp/p_ord" && JOLT_AOT_CACHE=0 JOLT_QUIET=1 "$jolt" -e "$ord_expr" 2>"$tmp/log" || true)"
p1="$(cd "$tmp/p_ord" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_ord" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$ord_expr" 2>"$tmp/log" || true)"
p1_c="$(grep -c '\[jolt.aot\] cached-ir ord\.core' "$tmp/log" || true)"
p2="$(cd "$tmp/p_ord" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_ord" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$ord_expr" 2>"$tmp/log" || true)"
p2_h="$(grep -c '\[jolt.aot\] hit-ir ord\.core' "$tmp/log" || true)"
p2_m="$(grep -c '\[jolt.aot\] miss-ir ord\.core' "$tmp/log" || true)"
if [ "$p0" = "[1 2 3 4] 0 6" ] && [ "$p1" = "$p0" ] && [ "$p1_c" = 1 ] \
   && [ "$p2" = "$p0" ] && [ "$p2_h" = 1 ] && [ "$p2_m" = 0 ]; then
  ok "(p) var-def-ordinal replay parity on .jirc warm hit ($p2)"
else
  bad "(p) p0='$p0' p1='$p1'(c=$p1_c) p2='$p2'(h=$p2_h,m=$p2_m)"
fi

# (q) Macro-time side effects / interleaved compile-time vs runtime eval replay
mkdir -p "$tmp/p_mt/src/mt" "$tmp/c_mt"
echo '{:paths ["src"]}' > "$tmp/p_mt/deps.edn"
cat > "$tmp/p_mt/src/mt/core.clj" <<'EOF'
(ns mt.core)
(def events (atom []))
(eval '(do (def keys 1) (swap! events conj :rt-before)))
(defmacro mk []
  (eval '(do (def made 5) (swap! events conj :macro-eval)))
  '(swap! events conj :macro-expand))
(mk)
(eval '(swap! events conj :rt-after))
(defn probe [] [@events keys made])
EOF
c_mt="$tmp/c_mt"
mt_expr='(require (quote mt.core)) (println (mt.core/probe))'
q0="$(cd "$tmp/p_mt" && JOLT_AOT_CACHE=0 JOLT_QUIET=1 "$jolt" -e "$mt_expr" 2>"$tmp/log" || true)"
q0_w="$(grep -c 'WARNING: keys already refers' "$tmp/log" || true)"
q1="$(cd "$tmp/p_mt" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_mt" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$mt_expr" 2>"$tmp/log" || true)"
q1_w="$(grep -c 'WARNING: keys already refers' "$tmp/log" || true)"
q1_c="$(grep -c '\[jolt.aot\] cached-ir mt\.core' "$tmp/log" || true)"
q1_so="$(find "$c_mt" -name '*.so' | wc -l | tr -d ' ')"
q2="$(cd "$tmp/p_mt" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_mt" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$mt_expr" 2>"$tmp/log" || true)"
q2_w="$(grep -c 'WARNING: keys already refers' "$tmp/log" || true)"
q2_h="$(grep -c '\[jolt.aot\] hit-ir mt\.core' "$tmp/log" || true)"
q2_m="$(grep -c '\[jolt.aot\] miss-ir mt\.core' "$tmp/log" || true)"
q_want="[[:rt-before :macro-eval :macro-expand :rt-after] 1 5]"
if [ "$q0" = "$q_want" ] && [ "$q0_w" = 1 ] \
   && [ "$q1" = "$q_want" ] && [ "$q1_w" = 1 ] && [ "$q1_c" = 1 ] && [ "$q1_so" = 0 ] \
   && [ "$q2" = "$q_want" ] && [ "$q2_w" = 1 ] && [ "$q2_h" = 1 ] && [ "$q2_m" = 0 ]; then
  ok "(q) macro-time eval and interleaved runtime eval replay identically on .jirc hit"
else
  bad "(q) q0='$q0'(w=$q0_w) q1='$q1'(w=$q1_w,c=$q1_c,so=$q1_so) q2='$q2'(w=$q2_w,h=$q2_h,m=$q2_m)"
fi

# (r) Pre-populated read-only .jirc cache hit and edited-source miss-readonly fallback
mkdir -p "$tmp/p_ro/src/ro" "$tmp/c_ro"
echo '{:paths ["src"]}' > "$tmp/p_ro/deps.edn"
cat > "$tmp/p_ro/src/ro/core.clj" <<'EOF'
(ns ro.core)
(defn answer [] 42)
EOF
c_ro="$tmp/c_ro"
ro_expr='(require (quote ro.core)) (println (ro.core/answer))'
r1="$(cd "$tmp/p_ro" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_ro" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$ro_expr" 2>"$tmp/log" || true)"
r1_c="$(grep -c '\[jolt.aot\] cached-ir ro\.core' "$tmp/log" || true)"
chmod -R a-w "$c_ro"
if [ -w "$c_ro" ]; then
  chmod -R u+w "$c_ro"
  echo "SKIP: (r) chmod a-w did not restrict current user"
else
  r2_rc=0
  r2="$(cd "$tmp/p_ro" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_ro" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$ro_expr" 2>"$tmp/log")" || r2_rc=$?
  r2_h="$(grep -c '\[jolt.aot\] hit-ir ro\.core' "$tmp/log" || true)"
  r2_m="$(grep -c '\[jolt.aot\] miss' "$tmp/log" || true)"
  sleep 1
  cat > "$tmp/p_ro/src/ro/core.clj" <<'EOF'
(ns ro.core)
(defn answer [] 43)
EOF
  r3_rc=0
  r3="$(cd "$tmp/p_ro" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_ro" JOLT_DEBUG=1 JOLT_QUIET=1 "$jolt" -e "$ro_expr" 2>"$tmp/log")" || r3_rc=$?
  r3_mr="$(grep -c '\[jolt.aot\] miss-readonly ro\.core' "$tmp/log" || true)"
  r3_mi="$(grep -c '\[jolt.aot\] miss-ir ro\.core' "$tmp/log" || true)"
  r3_err="$(grep -c 'could not cache' "$tmp/log" || true)"
  chmod -R u+w "$c_ro"
  if [ "$r1" = 42 ] && [ "$r1_c" = 1 ] \
     && [ "$r2" = 42 ] && [ "$r2_rc" = 0 ] && [ "$r2_h" = 1 ] && [ "$r2_m" = 0 ] \
     && [ "$r3" = 43 ] && [ "$r3_rc" = 0 ] && [ "$r3_mr" = 1 ] && [ "$r3_mi" = 0 ] && [ "$r3_err" = 0 ]; then
    ok "(r) pre-populated read-only .jirc serves hit and falls back via miss-readonly on edit"
  else
    bad "(r) r1='$r1'(c=$r1_c) r2='$r2'(rc=$r2_rc,h=$r2_h,m=$r2_m) r3='$r3'(rc=$r3_rc,mr=$r3_mr,mi=$r3_mi,err=$r3_err)"
  fi
fi

# (s) :reload and :reload-all bypass .jirc (neither read nor write) and pick up edits
mkdir -p "$tmp/p_rl/src/rl" "$tmp/c_rl"
echo '{:paths ["src"]}' > "$tmp/p_rl/deps.edn"
cat > "$tmp/p_rl/src/rl/dep.clj" <<'EOF'
(ns rl.dep)
(defn d [] 1)
EOF
cat > "$tmp/p_rl/src/rl/top.clj" <<'EOF'
(ns rl.top (:require [rl.dep :as d]))
(defn t [] (+ 10 (d/d)))
EOF
c_rl="$tmp/c_rl"
s1="$(cd "$tmp/p_rl" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_rl" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e '(require (quote rl.top) :reload-all) (println (rl.top/t))' 2>"$tmp/log" || true)"
s1_jirc="$(find "$c_rl" -name '*.jirc' | wc -l | tr -d ' ')"
s2="$(cd "$tmp/p_rl" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_rl" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e '(require (quote rl.top)) (println (rl.top/t))' 2>"$tmp/log" || true)"
s2_jirc="$(find "$c_rl" -name '*.jirc' | wc -l | tr -d ' ')"
s3="$(cd "$tmp/p_rl" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_rl" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e '(require (quote rl.top) :reload) (println (rl.top/t))' 2>"$tmp/log" || true)"
s3_h="$(grep -c '\[jolt.aot\] hit-ir rl\.top' "$tmp/log" || true)"
s3_c="$(grep -c '\[jolt.aot\] cached-ir rl\.top' "$tmp/log" || true)"
s4="$(cd "$tmp/p_rl" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_rl" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e '
        (require (quote rl.top))
        (let [a (rl.top/t)]
          (spit "src/rl/dep.clj" "(ns rl.dep)\n(defn d [] 2)\n")
          (spit "src/rl/top.clj" "(ns rl.top (:require [rl.dep :as d]))\n(defn t [] (+ 20 (d/d)))\n")
          (require (quote rl.top) :reload)
          (let [b (rl.top/t)]
            (require (quote rl.top) :reload-all)
            (println a b (rl.top/t))))' 2>"$tmp/log" || true)"
s4_h="$(grep -c '\[jolt.aot\] hit-ir rl\.' "$tmp/log" || true)"
s4_c="$(grep -c '\[jolt.aot\] cached-ir rl\.' "$tmp/log" || true)"
s4_m="$(grep -c '\[jolt.aot\] miss-ir rl\.' "$tmp/log" || true)"
if [ "$s1" = 11 ] && [ "$s1_jirc" = 0 ] \
   && [ "$s2" = 11 ] && [ "$s2_jirc" = 2 ] \
   && [ "$s3" = 11 ] && [ "$s3_h" = 0 ] && [ "$s3_c" = 0 ] \
   && [ "$s4" = "11 21 22" ] && [ "$s4_h" = 2 ] && [ "$s4_c" = 0 ] && [ "$s4_m" = 0 ]; then
  ok "(s) :reload and :reload-all bypass .jirc and reflect edits"
else
  bad "(s) s1='$s1'(jirc=$s1_jirc) s2='$s2'(jirc=$s2_jirc) s3='$s3'(h=$s3_h,c=$s3_c) s4='$s4'(h=$s4_h,c=$s4_c,m=$s4_m)"
fi

# (t) Stack-trace file/line source locations preserved on .jirc hit
mkdir -p "$tmp/p_st/src/st" "$tmp/c_st"
echo '{:paths ["src"]}' > "$tmp/p_st/deps.edn"
cat > "$tmp/p_st/src/st/core.clj" <<'EOF'
(ns st.core)
(defn boom [x]
  (throw (ex-info "st-boom" {:x x})))
EOF
c_st="$tmp/c_st"
st_expr='(require (quote st.core)) (st.core/boom 7)'
t1_rc=0
(cd "$tmp/p_st" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_st" JOLT_DEBUG=1 JOLT_QUIET=1 \
   "$jolt" -e "$st_expr" >"$tmp/t1.out" 2>"$tmp/t1.err") || t1_rc=$?
t1_so="$(find "$c_st" -name '*.so' | wc -l | tr -d ' ')"
t2_rc=0
(cd "$tmp/p_st" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_st" JOLT_DEBUG=1 JOLT_QUIET=1 \
   "$jolt" -e "$st_expr" >"$tmp/t2.out" 2>"$tmp/t2.err") || t2_rc=$?
t1_c="$(grep -c '\[jolt.aot\] cached-ir st\.core' "$tmp/t1.err" || true)"
t2_h="$(grep -c '\[jolt.aot\] hit-ir st\.core' "$tmp/t2.err" || true)"
t2_m="$(grep -c '\[jolt.aot\] miss-ir st\.core' "$tmp/t2.err" || true)"
cp "$tmp/t2.err" "$tmp/log"
if [ "$t1_rc" -ne 0 ] && [ "$t2_rc" -ne 0 ] \
   && [ "$t1_c" = 1 ] && [ "$t1_so" = 0 ] && [ "$t2_h" = 1 ] && [ "$t2_m" = 0 ] \
   && grep -q 'st-boom' "$tmp/t1.err" && grep -q 'st\.core/boom' "$tmp/t1.err" && grep -q 'st/core\.clj:3' "$tmp/t1.err" \
   && grep -q 'st-boom' "$tmp/t2.err" && grep -q 'st\.core/boom' "$tmp/t2.err" && grep -q 'st/core\.clj:3' "$tmp/t2.err"; then
  ok "(t) stack-trace file:line (st/core.clj:3) preserved on .jirc hit"
else
  bad "(t) t1_rc=$t1_rc(c=$t1_c,so=$t1_so) t2_rc=$t2_rc(h=$t2_h,m=$t2_m)"
fi

# (u) Concurrent multi-process .jirc cache population without corruption
mkdir -p "$tmp/p_cc/src/cc" "$tmp/c_cc"
echo '{:paths ["src"]}' > "$tmp/p_cc/deps.edn"
cat > "$tmp/p_cc/src/cc/a.clj" <<'EOF'
(ns cc.a)
(defn va [] 20)
EOF
cat > "$tmp/p_cc/src/cc/b.clj" <<'EOF'
(ns cc.b (:require [cc.a :as a]))
(defn vb [] (+ (a/va) 22))
EOF
cat > "$tmp/p_cc/src/cc/core.clj" <<'EOF'
(ns cc.core (:require [cc.b :as b]))
(defn answer [] (b/vb))
EOF
c_cc="$tmp/c_cc"
cc_expr='(require (quote cc.core)) (println (cc.core/answer))'
u_ok=1
u_pids=""
for w in 1 2 3 4 5 6; do
  ( cd "$tmp/p_cc" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_cc" JOLT_QUIET=1 \
      "$jolt" -e "$cc_expr" >"$tmp/cc_$w.out" 2>"$tmp/cc_$w.err" ) &
  u_pids="$u_pids $!"
done
for p in $u_pids; do wait "$p" || u_ok=0; done
for w in 1 2 3 4 5 6; do
  if [ "$(tail -1 "$tmp/cc_$w.out" 2>/dev/null)" != "42" ]; then
    u_ok=0
    cat "$tmp/cc_$w.err" >> "$tmp/log" 2>/dev/null || true
  fi
done
u_tmps="$(find "$c_cc" -name '*.tmp*' | wc -l | tr -d ' ')"
u_jirc="$(find "$c_cc" -name '*.jirc' | wc -l | tr -d ' ')"
u_so="$(find "$c_cc" -name '*.so' | wc -l | tr -d ' ')"
u_warm="$(cd "$tmp/p_cc" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_cc" JOLT_DEBUG=1 JOLT_QUIET=1 \
          "$jolt" -e "$cc_expr" 2>"$tmp/log" || true)"
u_h="$(grep -c '\[jolt.aot\] hit-ir cc\.' "$tmp/log" || true)"
u_m="$(grep -c '\[jolt.aot\] miss-ir cc\.' "$tmp/log" || true)"
u_cor="$(grep -c 'corrupt ir-cache' "$tmp/log" || true)"
if [ "$u_ok" = 1 ] && [ "$u_tmps" = 0 ] && [ "$u_jirc" = 3 ] && [ "$u_so" = 0 ] \
   && [ "$u_warm" = 42 ] && [ "$u_h" = 3 ] && [ "$u_m" = 0 ] && [ "$u_cor" = 0 ]; then
  ok "(u) concurrent multi-process .jirc population succeeds without corruption (6 procs, 3 .jirc)"
else
  bad "(u) ok=$u_ok tmps=$u_tmps jirc=$u_jirc so=$u_so warm='$u_warm' h=$u_h m=$u_m corrupt=$u_cor"
fi

# (v) Same-length single-bit payload corruption (valid manifest) detected on single-open warm hit
v_jirc="$(find "$c_cc" -name '*cc.core*.jirc' | head -1)"
"$jolt" -e "(require (quote jolt.scheme)) (jolt.scheme/eval-string \"(let* ((p \\\"$v_jirc\\\") (bv (call-with-port (open-file-input-port p) get-bytevector-all)) (i (- (bytevector-length bv) 1))) (bytevector-u8-set! bv i (fxxor (bytevector-u8-ref bv i) 1)) (call-with-port (open-file-output-port p (file-options no-fail)) (lambda (o) (put-bytevector o bv))))\")" >/dev/null 2>"$tmp/log" || true
v1="$(cd "$tmp/p_cc" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_cc" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e "$cc_expr" 2>"$tmp/log" || true)"
v1_cor="$(grep -c 'corrupt ir-cache for cc\.core' "$tmp/log" || true)"
v2="$(cd "$tmp/p_cc" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_cc" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e "$cc_expr" 2>"$tmp/log" || true)"
v2_h="$(grep -c '\[jolt.aot\] hit-ir cc\.' "$tmp/log" || true)"
v2_cor="$(grep -c 'corrupt ir-cache' "$tmp/log" || true)"
if [ "$v1" = 42 ] && [ "$v1_cor" = 1 ] && [ "$v2" = 42 ] && [ "$v2_h" = 3 ] && [ "$v2_cor" = 0 ]; then
  ok "(v) same-length single-bit payload corruption detected and repaired on warm hit"
else
  bad "(v) v1='$v1' cor=$v1_cor v2='$v2' h=$v2_h cor2=$v2_cor"
fi

# (w) Single-open / single-manifest-decode invariant on warm Run 2 + single header probe on Run 1
c_so1="$tmp/c_so1"
mkdir -p "$c_so1"
cat > "$tmp/w_inst.ss" <<'EOF'
(let ()
  (define cnts (make-eq-hashtable))
  (define (inc! k) (hashtable-set! cnts k (fx+ 1 (hashtable-ref cnts k 0))))
  (define (wrap k f) (lambda args (inc! k) (apply f args)))
  (set! jirc-read-header (wrap 'hdr jirc-read-header))
  (set! jirc-read-file (wrap 'file jirc-read-file))
  (set! jirc-decode-manifest (wrap 'man jirc-decode-manifest))
  (set! jirc-decode-verified-file (wrap 'ver jirc-decode-verified-file))
  (set! jirc-bv-hash2 (wrap 'hash jirc-bv-hash2))
  (set-top-level-value! 'w-summary
    (lambda ()
      (format "hdr=~a file=~a man=~a ver=~a hash=~a"
              (hashtable-ref cnts 'hdr 0)
              (hashtable-ref cnts 'file 0)
              (hashtable-ref cnts 'man 0)
              (hashtable-ref cnts 'ver 0)
              (hashtable-ref cnts 'hash 0)))))
EOF
w_expr="(require (quote jolt.scheme)) (jolt.scheme/eval-string \"(load \\\"$tmp/w_inst.ss\\\")\") (require (quote cc.core)) (println (cc.core/answer) (jolt.scheme/eval-string \"(w-summary)\"))"
w1="$(cd "$tmp/p_cc" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_so1" JOLT_QUIET=1 "$jolt" -e "$w_expr" 2>"$tmp/log" || true)"
w2="$(cd "$tmp/p_cc" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_so1" JOLT_QUIET=1 "$jolt" -e "$w_expr" 2>"$tmp/log" || true)"
if [ "$w1" = "42 hdr=3 file=0 man=0 ver=0 hash=6" ] \
   && [ "$w2" = "42 hdr=3 file=0 man=3 ver=3 hash=6" ]; then
  ok "(w) Run 1 probes header 1x/ns and warm Run 2 opens+decodes manifest 1x/ns (0 re-opens)"
else
  bad "(w) w1='$w1' w2='$w2'"
fi

# (x) Concurrent multi-thread jirc-write-file! to same path uses thread-safe temp paths
c_mt="$tmp/c_mt"
mkdir -p "$c_mt"
cat > "$tmp/x_mt.ss" <<EOF
(set-top-level-value! 'x-run
  (lambda ()
    (let* ((target "$c_mt/shared.jirc")
           (mu (make-mutex))
           (cv (make-condition))
           (done 0)
           (ok 0)
           (n 8))
      (do ((i 0 (fx+ i 1))) ((fx=? i n))
        (fork-thread
          (lambda ()
            (let ((r (and (jirc-write-file! target "fp-mt" 1 "fk-mt" '() 0 '() 'unknown '() '() '())
                          (jirc-write-file! target "fp-mt" 1 "fk-mt" '() 0 '() 'unknown '() '() '()))))
              (with-mutex mu
                (when r (set! ok (fx+ ok 1)))
                (set! done (fx+ done 1))
                (when (fx=? done n) (condition-signal cv)))))))
      (with-mutex mu
        (let wait ()
          (unless (fx=? done n)
            (condition-wait cv mu)
            (wait))))
      (let* ((hdr (jirc-read-header target "fp-mt" #t))
             (dec (and hdr (jirc-decode-verified-file hdr (jirc-manifest-bv hdr)))))
        (format "ok=~a/~a dec=~a" ok n (and (pair? dec) #t))))))
EOF
x_out="$("$jolt" -e "(require (quote jolt.scheme)) (jolt.scheme/eval-string \"(load \\\"$tmp/x_mt.ss\\\")\") (println (jolt.scheme/eval-string \"(x-run)\"))" 2>"$tmp/log" || true)"
x_tmps="$(find "$c_mt" -name '*.tmp*' | wc -l | tr -d ' ')"
if [ "$x_out" = "ok=8/8 dec=#t" ] && [ "$x_tmps" = 0 ]; then
  ok "(x) concurrent multi-thread jirc-write-file! to same path succeeds cleanly (8 threads, 0 .tmp)"
else
  bad "(x) out='$x_out' tmps=$x_tmps"
fi

# (y) Legacy v3-format .jirc on disk is rejected cleanly and rewritten as v4
y_jirc="$(find "$c_cc" -name '*cc.core*.jirc' | head -1)"
"$jolt" -e "(require (quote jolt.scheme)) (jolt.scheme/eval-string \"(let* ((p \\\"$y_jirc\\\") (bv (call-with-port (open-file-input-port p) get-bytevector-all))) (bytevector-u32-set! bv 8 3 (endianness little)) (call-with-port (open-file-output-port p (file-options no-fail)) (lambda (o) (put-bytevector o bv))))\")" >/dev/null 2>"$tmp/log" || true
y1="$(cd "$tmp/p_cc" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_cc" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e "$cc_expr" 2>"$tmp/log" || true)"
y1_c="$(grep -c '\[jolt.aot\] cached-ir cc\.core' "$tmp/log" || true)"
y1_h="$(grep -c '\[jolt.aot\] hit-ir cc\.core' "$tmp/log" || true)"
y1_cor="$(grep -c 'corrupt ir-cache' "$tmp/log" || true)"
y_ver="$("$jolt" -e "(require (quote jolt.scheme)) (println (jolt.scheme/eval-string \"(let ((bv (call-with-port (open-file-input-port \\\"$y_jirc\\\") get-bytevector-all))) (bytevector-u32-ref bv 8 (endianness little)))\"))" 2>"$tmp/log" || true)"
y2="$(cd "$tmp/p_cc" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_cc" JOLT_DEBUG=1 JOLT_QUIET=1 \
      "$jolt" -e "$cc_expr" 2>"$tmp/log" || true)"
y2_h="$(grep -c '\[jolt.aot\] hit-ir cc\.' "$tmp/log" || true)"
y2_m="$(grep -c '\[jolt.aot\] miss-ir cc\.' "$tmp/log" || true)"
if [ "$y1" = 42 ] && [ "$y1_c" = 1 ] && [ "$y1_h" = 0 ] && [ "$y1_cor" = 0 ] \
   && [ "$y_ver" = 4 ] && [ "$y2" = 42 ] && [ "$y2_h" = 3 ] && [ "$y2_m" = 0 ]; then
  ok "(y) v3-format .jirc on disk rejected cleanly, rewritten as v4, and warm-hit on next run"
else
  bad "(y) y1='$y1'(c=$y1_c,h=$y1_h,cor=$y1_cor) ver='$y_ver' y2='$y2'(h=$y2_h,m=$y2_m)"
fi

# (z) Already-loaded transitive deps read header-only after :reload and pin 0 bytevectors
mkdir -p "$tmp/p_pin/src/pin" "$tmp/c_pin"
echo '{:paths ["src"]}' > "$tmp/p_pin/deps.edn"
cat > "$tmp/p_pin/src/pin/a.clj" <<'EOF'
(ns pin.a)
(defn va [] 20)
EOF
cat > "$tmp/p_pin/src/pin/b.clj" <<'EOF'
(ns pin.b (:require [pin.a :as a]))
(defmacro wrap-add [x] `(+ (a/va) ~x))
(defn vb [] (wrap-add 2))
EOF
cat > "$tmp/p_pin/src/pin/c.clj" <<'EOF'
(ns pin.c (:require [pin.a :as a] [pin.b :as b]))
(defn val [] (+ (a/va) (b/vb)))
EOF
c_pin="$tmp/c_pin"
z_pop="$(cd "$tmp/p_pin" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_pin" JOLT_QUIET=1 \
         "$jolt" -e "(require (quote pin.c)) (println (pin.c/val))" 2>"$tmp/log" || true)"
cat > "$tmp/z_inst.ss" <<'EOF'
(let ()
  (define full-cnt 0)
  (define only-cnt 0)
  (define file-cnt 0)
  (define orig-hdr jirc-read-header)
  (define orig-file jirc-read-file)
  (set! jirc-read-header
    (lambda args
      (if (and (pair? (cddr args)) (caddr args))
          (set! full-cnt (fx+ full-cnt 1))
          (set! only-cnt (fx+ only-cnt 1)))
      (apply orig-hdr args)))
  (set! jirc-read-file
    (lambda args
      (set! file-cnt (fx+ file-cnt 1))
      (apply orig-file args)))
  (set-top-level-value! 'z-reset!
    (lambda () (set! full-cnt 0) (set! only-cnt 0) (set! file-cnt 0)))
  (set-top-level-value! 'z-summary
    (lambda ()
      (let-values (((ks vs) (hashtable-entries aot-jirc-hdr-memo)))
        (let loop ((i 0) (memo 0) (pinned 0))
          (if (fx=? i (vector-length ks))
              (format "memo=~a pinned=~a full=~a only=~a file=~a"
                      memo pinned full-cnt only-cnt file-cnt)
              (let* ((v (vector-ref vs i))
                     (bv (and (vector? v) (jirc-manifest-bv v))))
                (loop (fx+ i 1)
                      (fx+ memo 1)
                      (if (bytevector? bv) (fx+ pinned 1) pinned)))))))))
EOF
z_expr="(require (quote jolt.scheme)) (jolt.scheme/eval-string \"(load \\\"$tmp/z_inst.ss\\\")\") (require (quote pin.a)) (require (quote pin.b)) (require (quote pin.b) :reload) (jolt.scheme/eval-string \"(z-reset!)\") (require (quote pin.c)) (println (pin.c/val) (jolt.scheme/eval-string \"(z-summary)\"))"
z_out="$(cd "$tmp/p_pin" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_pin" JOLT_QUIET=1 \
         "$jolt" -e "$z_expr" 2>"$tmp/log" || true)"
if [ "$z_pop" = 42 ] && [ "$z_out" = "42 memo=3 pinned=0 full=1 only=2 file=0" ]; then
  ok "(z) :reload + dependent require reads already-loaded deps header-only and pins 0 bytevectors"
else
  bad "(z) z_pop='$z_pop' z_out='$z_out'"
fi

# (aa) Scope exit clears pre-read .jirc bytevector for a dep keyed during root lookup that never loads
mkdir -p "$tmp/p_scope/src/sc" "$tmp/c_scope"
echo '{:paths ["src"]}' > "$tmp/p_scope/deps.edn"
cat > "$tmp/p_scope/src/sc/dep.clj" <<'EOF'
(ns sc.dep)
(defn val [] 10)
EOF
cat > "$tmp/p_scope/src/sc/root.clj" <<'EOF'
(ns sc.root)
(def loaded-dep?
  (if (find-ns 'sc.skip)
    false
    (do (require 'sc.dep) true)))
(defn val [] (if loaded-dep? ((resolve 'sc.dep/val)) 42))
EOF
c_scope="$tmp/c_scope"
aa_pop="$(cd "$tmp/p_scope" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_scope" JOLT_QUIET=1 \
          "$jolt" -e "(require (quote sc.root)) (println (sc.root/val))" 2>"$tmp/log" || true)"
aa_expr="(require (quote jolt.scheme)) (jolt.scheme/eval-string \"(load \\\"$tmp/z_inst.ss\\\")\") (create-ns (quote sc.skip)) (require (quote sc.root)) (println (sc.root/val) (nil? (find-ns (quote sc.dep))) (jolt.scheme/eval-string \"(z-summary)\"))"
aa_out="$(cd "$tmp/p_scope" && JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$c_scope" JOLT_DEBUG=1 JOLT_QUIET=1 \
          "$jolt" -e "$aa_expr" 2>"$tmp/log" || true)"
aa_hit="$(grep -c '\[jolt.aot\] hit-ir sc\.root' "$tmp/log" || true)"
if [ "$aa_pop" = 10 ] && [ "$aa_hit" = 1 ] \
   && [ "$aa_out" = "42 true memo=2 pinned=0 full=2 only=0 file=0" ]; then
  ok "(aa) scope exit clears pre-read .jirc bytevector of dep that never loads"
else
  bad "(aa) aa_pop='$aa_pop' aa_hit=$aa_hit aa_out='$aa_out'"
fi

echo "aot-ir-cache smoke: $pass passed, $fails failed"
[ "$fails" = 0 ]
