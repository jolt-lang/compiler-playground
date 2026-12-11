;; run-infer.ss — inference / success-type-checking gate (jolt.passes.types).
;;
;; The corpus and unit gates compile through run-passes' const-fold-only branch,
;; so the inference walk (jolt.passes.types) runs only under `jolt build --opt` —
;; buildsmoke exercises it on one trivial app and asserts stdout only. This gate
;; drives the pass DIRECTLY: analyze a source string to IR, then call the public
;; checker/driver entry points (check-form, infer-body, the set-*! registries) and
;; assert their observable output (diagnostic counts, collected calls/escapes). It
;; pins the behavior the inference walk's internal state produces, so a refactor of
;; that state is gate-validatable.
;;
;;   chez --script host/chez/run-infer.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")
;; Inference fixtures analyze fragments with intentionally-free symbols (foo,
;; bar) — this gate tests TYPE inference, not resolution. Late-bind them like
;; the analyzer's nREPL escape hatch; the corpus/unit gates stay strict.
(jolt-push-thread-bindings
  (jolt-hash-map (jolt-var "clojure.core" "*allow-unresolved-vars*") #t))

(define analyze            (var-deref "jolt.analyzer" "analyze"))
(define check-form         (var-deref "jolt.passes.types" "check-form"))
(define infer-body         (var-deref "jolt.passes.types" "infer-body"))
(define reset-escapes!     (var-deref "jolt.passes.types" "reset-escapes!"))
(define collected-escapes  (var-deref "jolt.passes.types" "collected-escapes"))
(define set-record-shapes! (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-vtypes!        (var-deref "jolt.passes.types" "set-vtypes!"))
(define set-check-mode!    (var-deref "jolt.passes.types" "set-check-mode!"))
(define run-inference      (var-deref "jolt.passes.types" "run-inference"))
(define take-diags!        (var-deref "jolt.passes.types" "take-diags!"))
(define reinfer-def        (var-deref "jolt.passes.types" "reinfer-def"))
;; one compilation-unit context threaded through the pass API (was module-global state).
(define U ((var-deref "jolt.passes.types" "new-unit")))

;; analyze a source string to its IR node (fresh ctx, ns "user", no passes).
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define kw (lambda (n) (keyword #f n)))
;; number of success-type diagnostics check-form produces for src.
(define (diags src strict?) (jolt-count (check-form U (anode src) strict?)))
;; argument count of the :invoke node run-inference hands back — a pattern helper
;; that rebuilds :args must reproduce every argument it was given.
(define (inferred-argc src)
  (jolt-count (jolt-get (run-inference U (anode src)) (keyword #f "args"))))

;; --- core error-domain checking (strict not required) -----------------------
(gate-check "num-op on keyword"        (diags "(+ 1 :k)" #f) 1)
(gate-check "num-op all numbers"       (diags "(+ 1 2)" #f) 0)
(gate-check "count on number"          (diags "(count 5)" #f) 1)
(gate-check "count on vector"          (diags "(count [1 2])" #f) 0)
(gate-check "lenient (:k 5)"           (diags "(:k 5)" #f) 0)
(gate-check "call a number"            (diags "(5 1)" #f) 1)
(gate-check "nested count return type" (diags "(+ 1 (count :k))" #f) 1)

;; --- walk arms thread the type env ------------------------------------------
(gate-check "let binds kw"             (diags "(let [x :k] (+ x 1))" #f) 1)
(gate-check "let binds ok"             (diags "(let [x 1] (+ x 1))" #f) 0)
(gate-check "if then branch error"     (diags "(if true (+ 1 :k) 2)" #f) 1)
(gate-check "do statement error"       (diags "(do (+ 1 :k) 2)" #f) 1)
(gate-check "mapv seeds element type"  (diags "(mapv (fn [x] (+ x 1)) [:a :b])" #f) 1)
(gate-check "mapv ok element type"     (diags "(mapv (fn [x] (+ x 1)) [1 2])" #f) 0)
(gate-check "reduce seeds element"     (diags "(reduce (fn [acc x] (+ acc x)) 0 [:a])" #f) 1)

;; --- the HOF/lookup pattern helpers preserve every argument ------------------
;; Each helper rebuilds :args from the operands it inferred. map/mapv/mapcat take
;; one collection PER fn parameter, so a helper that rebuilds a fixed [f coll]
;; pair silently drops the extra collections: the emitted (jolt-map f c1) then
;; hands the 2-ary closure one element and Chez raises an arity error. These rows
;; run the same walk `jolt build` does in release/--opt mode (the corpus and unit
;; gates compile through the const-fold-only branch and never reach it).
(gate-check "map keeps one coll"       (inferred-argc "(map (fn [x] x) [1 2])") 2)
(gate-check "map keeps two colls"      (inferred-argc "(map (fn [x y] x) [1 2] [3 4])") 3)
(gate-check "map keeps three colls"    (inferred-argc "(map (fn [x y z] x) [1] [2] [3])") 4)
(gate-check "mapv keeps two colls"     (inferred-argc "(mapv (fn [x y] x) [1 2] [3 4])") 3)
(gate-check "mapcat keeps two colls"   (inferred-argc "(mapcat (fn [x y] [x]) [1 2] [3 4])") 3)
;; over-arity calls to the fixed-shape helpers fall through to the generic call
;; path rather than being silently truncated to the shape the helper knows.
(gate-check "reduce keeps init + coll" (inferred-argc "(reduce (fn [a x] a) 0 [1 2])") 3)
(gate-check "over-arity reduce intact" (inferred-argc "(reduce (fn [a x] a) 0 [1 2] [3 4])") 4)
(gate-check "get keeps default"        (inferred-argc "(get {:k 1} :k 0)") 3)
(gate-check "over-arity get intact"    (inferred-argc "(get {:k 1} :k 0 :extra)") 4)

;; --- strict user-function domains (checking-box / diag-memo / user-sig) ------
(gate-check "user wrong arg type"      (diags "(do (defn f [x] (+ x 1)) (f :k))" #t) 1)
(gate-check "user wrong arity"         (diags "(do (defn g [x] x) (g 1 2))" #t) 1)
(gate-check "user call ok"             (diags "(do (defn h [x] (+ x 1)) (h 3))" #t) 0)
(gate-check "user domains off w/o strict" (diags "(do (defn f [x] (+ x 1)) (f :k))" #f) 0)
;; recursive user fn terminates (cycle guard) and still flags the bad arg
(gate-check "user recursive terminates"
       (diags "(do (defn rf [x] (+ x (rf x))) (rf :k))" #t) 1)

;; --- infer-body collects calls + escapes ------------------------------------
(reset-escapes! U)
(let ((r (infer-body U (anode "(do (foo 1) (bar 2) (map inc [1]))") (jolt-hash-map))))
  (gate-check "infer-body calls" (jolt-count (jolt-nth r 2)) 3)        ; foo, bar, map
  (gate-check "infer-body escapes" (jolt-count (collected-escapes U)) 1)) ; inc (value position)

;; --- the walk descends through EVERY node, including ops it has no arm for --
;; `infer`'s per-op cond ends in a fallback. Answering :any there is right — the
;; pass has no opinion about such a node's type — but the fallback must still walk
;; the node's children, or nothing inside is annotated and every record read and
;; numeric op in the subtree quietly falls back to the generic path.
;;
;; That is not hypothetical. The inline pass wraps a spliced body in :coerce to
;; carry a callee's ^double/^long return coercion, :coerce had no arm, and so every
;; inlined copy of a return-hinted fn came out untyped: its field reads emitted
;; jolt-get instead of a slot read and its arithmetic the generic ops, which made
;; declaring a return type roughly halve the speed of the fn's inlined copies.
;;
;; Collected calls are the probe: a call inside the node is seen only if the walk
;; reached it. One case for :coerce (which has an arm now) and one for an op that
;; has none and carries a child, so the fallback itself is pinned.
;; :coerce has an arm of its own, so what it must be pinned on is the TYPE it
;; answers, not the walk — the fallback below would walk it either way. The arm is
;; what lets a spliced ^double body's RESULT type as a double for the code around
;; it rather than degrading to :any.
(let ((coerce-node (var-deref "jolt.ir" "coerce-node")))
  (reset-escapes! U)
  (let ((r (infer-body U (coerce-node (kw "double") (anode "(foo 1)")) (jolt-hash-map))))
    (gate-check "infer walks through :coerce" (jolt-count (jolt-nth r 2)) 1)
    (gate-check "a :coerce :double types as :double" (jolt-nth r 0) (kw "double"))))
(reset-escapes! U)
(let* ((unhandled (jolt-hash-map (kw "op") (kw "set-var")
                                 (kw "the-var") (jolt-hash-map (kw "op") (kw "the-var")
                                                               (kw "ns") "user" (kw "name") "sink")
                                 (kw "val") (anode "(foo 1)")))
       (r (infer-body U unhandled (jolt-hash-map))))
  (gate-check "infer walks through an op with no arm" (jolt-count (jolt-nth r 2)) 1))

;; --- the record-shapes registry feeds call-result types --------------------
;; without shapes a (->P …) call result is :any (accepted); with the registry it
;; types as a struct, so an arithmetic op over it is provably not-a-number.
(gate-check "ctor result :any w/o shapes" (diags "(+ (->P 1) 1)" #f) 0)
(set-record-shapes! U
  (jolt-hash-map "user/->P"
                 (jolt-hash-map (keyword #f "fields") (jolt-vector (keyword #f "x"))
                                (keyword #f "tags")   (jolt-vector jolt-nil)
                                (keyword #f "type")   "user.P")))
(gate-check "ctor result struct w/ shapes" (diags "(+ (->P 1) 1)" #f) 1)
(set-record-shapes! U (jolt-hash-map))

;; --- reinfer-def honors check-mode -----------------------------------------
;; When check-mode is on and a def is reinferred with WP seeds, the diagnostics
;; must be reported (they were silently lost before the fix).
(set-check-mode! U #t #f)
(let* ((node (anode "(defn f [x] (+ x :k))"))
       (ptmap (jolt-hash-map "x" (keyword #f "any"))))
  (reinfer-def U node ptmap)
  (gate-check "reinfer-def check-mode reports diags" (jolt-count (take-diags! U)) 1)
  (gate-check "reinfer-def diags drained after take" (jolt-count (take-diags! U)) 0))
(set-check-mode! U #f #f)
(let* ((node (anode "(defn f [x] (+ x :k))"))
       (ptmap (jolt-hash-map "x" (keyword #f "any"))))
  (reinfer-def U node ptmap)
  (gate-check "reinfer-def no diags when check-mode off" (jolt-count (take-diags! U)) 0))

;; --- the opt-path checker: run-inference emits, take-diags! drains -----------
;; (set-check-mode! on strict?) arms checking during the next run-inference; the
;; diagnostics are stashed for take-diags! to drain once.
(set-check-mode! U #t #f)
(run-inference U (anode "(+ 1 :k)"))
(gate-check "take-diags drains run-inference" (jolt-count (take-diags! U)) 1)
(gate-check "take-diags re-drained empty"     (jolt-count (take-diags! U)) 0)
(set-check-mode! U #f #f)
(run-inference U (anode "(+ 1 :k)"))
(gate-check "no diags when check-mode off"    (jolt-count (take-diags! U)) 0)

;; --- pred-on folds nil?/some? on a provably-nil operand ----------------------
;; A nil const initializer types as :nil, and :nil reaches pred-on's case table
;; (it slips past :any/:truthy/nilable?/union?). nil? must fold true, some? and
;; every type predicate false — the case table used to fold them the other way
;; because it assumed every concrete type is non-nil. These rows fail pre-remint
;; (the baked seed still has the old case table) and pass once the seed is reminted.
;; The third argument answers whether a struct's type tag is a defrecord; no
;; struct reaches it here.
(let* ((pred-on0 (var-deref "jolt.passes.types" "pred-on"))
       (pred-on (lambda (p t) (pred-on0 p t (lambda (tag) #f))))
       (t-nil (keyword #f "nil")))
  (gate-check "nil? on :nil folds true"      (pred-on "nil?"    t-nil) #t)
  (gate-check "some? on :nil folds false"    (pred-on "some?"   t-nil) #f)
  (gate-check "number? on :nil folds false"  (pred-on "number?" t-nil) #f)
  (gate-check "record? on :nil folds false"  (pred-on "record?" t-nil) #f)
  (gate-check "seq? on :nil folds false"     (pred-on "seq?"    t-nil) #f))

;; --- loop/fn-self bindings shadow in the inference tenv ----------------------
;; A loop var (or a (fn f [] …) self-name) that rebinds a record-typed outer
;; local must NOT keep the outer type — without shadowing (+ p 1) over the loop
;; body reports a num-op-on-record diag, and under --opt a bare slot read
;; miscompiles and crashes. With shadowing the rebound name is :any -> no diag.
;; The positive row confirms record typing outside the shadow is unchanged.
(set-record-shapes! U
  (jolt-hash-map "user/->P"
                 (jolt-hash-map (keyword #f "fields") (jolt-vector (keyword #f "x"))
                                (keyword #f "tags")   (jolt-vector jolt-nil)
                                (keyword #f "type")   "user.P")))
(gate-check "record local still num-op diag (unshadowed)"
       (diags "(let [p (->P 1.0 2.0)] (+ p 1))" #f) 1)
;; (the loop's p is a number: a leaked outer record type would be the diag. A
;; vector init is no longer a clean control -- the loop var is typed now, and
;; (+ [3 4] 1) is a genuine diag.)
(gate-check "loop var shadows record local (no diag)"
       (diags "(let [p (->P 1.0 2.0)] (loop [p 3] (+ p 1)))" #f) 0)
(gate-check "fn self-name shadows record local (no diag)"
       (diags "(let [f (->P 1.0 2.0)] ((fn f [] (+ f 1))))" #f) 0)
;; A loop var is the JOIN of its init and every recur that targets the loop: a
;; record every recur passes stays that record (so (+ p 1) is the record diag),
;; and one recur passing something else widens it (no diag).
(gate-check "loop var that stays a record is typed (diag)"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (recur (->P 2.0 3.0) (inc i)) (+ p 1)))" #f) 1)
(gate-check "loop var a recur widens is not (no diag)"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (recur [i] (inc i)) (+ p 1)))" #f) 0)
(gate-check "a recur in a nested loop does not feed the outer one"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (do (loop [p [1] j 0] (if (< j 1) (recur [2] (inc j)) p)) (recur (->P 2.0 3.0) (inc i))) (+ p 1)))" #f) 1)
(gate-check "a recur in a nested fn does not feed the outer loop"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (do ((fn [p] (if p (recur nil) p)) 1) (recur (->P 2.0 3.0) (inc i))) (+ p 1)))" #f) 1)
;; Loop inits bind in order, as let's do: q's init reads the loop's p, not an
;; outer p. Inferring every init in the outer env typed it from the wrong local.
(gate-check "a loop init sees the earlier loop binding"
       (diags "(let [p 1] (loop [p (->P 1.0 2.0) q (+ p 1)] q))" #f) 1)
;; --- case-based narrowing (jolt-3h7.1): a type test types the local it tests
;; in the guarded branch, and every conjunct of an and-chain does.
(define (ret-of s)
  (jolt-nth (infer-body U (anode (string-append "(let [x (first q) y (second q)] " s ")")) (jolt-hash-map)) 0))
(gate-check "string? narrows the then-branch" (ret-of "(if (string? x) x \"\")") (kw "str"))
(gate-check "keyword? narrows the then-branch" (ret-of "(if (keyword? x) x :k)") (kw "kw"))
(gate-check "number? narrows the then-branch" (ret-of "(if (number? x) x 0)") (kw "num"))
(gate-check "double? narrows to :double" (ret-of "(if (double? x) (* x x) 0.0)") (kw "double"))
(gate-check "an and-chain narrows each conjunct" (ret-of "(if (and (double? x) (double? y)) (+ x y) 0.0)") (kw "double"))
(gate-check "float? narrows nothing" (ret-of "(if (float? x) x 0.0)") (kw "any"))
(gate-check "the else branch is not narrowed" (ret-of "(if (string? x) \"\" x)") (kw "any"))
;; A 1-arg + * min max answers its argument, number or not ((+ nil) is nil, as on
;; the JVM): typing it :num folded (nil? y) over y = (+ x) to false in a build.
(gate-check "(+ x) has x's type, not :num" (ret-of "(+ x)") (kw "any"))
(gate-check "(min x) has x's type" (ret-of "(min x)") (kw "any"))
(gate-check "(+ x 1) is still a number" (ret-of "(+ x 1)") (kw "num"))
(gate-check "(+ s) over a proven string keeps :str" (ret-of "(let [s (str x)] (+ s))") (kw "str"))
(gate-check "a 1-arg min of a string is no checker error" (diags "(min \"s\")" #t) 0)
(gate-check "a 2-arg min of a string still is" (diags "(min \"s\" 1)" #t) 1)

;; --- diagnostic levels: :error only for a call that can never succeed ----------
;; "e/w/l" counts of :error / :warn / :lint diagnostics check-form gives src.
(define (lv src)
  (let ((ds (check-form U (anode src) #f)))
    (let loop ((i 0) (e 0) (w 0) (l 0))
      (if (= i (jolt-count ds))
          (format "~a/~a/~a" e w l)
          (let ((k (jolt-get (jolt-nth ds i) (kw "level") jolt-nil)))
            (loop (+ i 1) (if (eq? k (kw "error")) (+ e 1) e)
                  (if (eq? k (kw "warn")) (+ w 1) w) (if (eq? k (kw "lint")) (+ l 1) l)))))))
(gate-check "literal string to + is an error"     (lv "(+ \"s\" 1)") "1/0/0")
(gate-check "count of a keyword is an error"      (lv "(count :a)") "1/0/0")
(gate-check "calling a string is an error"        (lv "(\"s\" 1)") "1/0/0")
(gate-check "error inside a never-called fn"      (lv "(fn [] (inc :k))") "1/0/0")
(gate-check "narrowed by string? then + is an error" (lv "(fn [x] (if (string? x) (+ x 1) 0))") "1/0/0")
(gate-check "the else branch is not narrowed"     (lv "(fn [x] (if (string? x) 0 (+ x 1)))") "0/0/0")
(gate-check "inside a catching try it warns"      (lv "(try (count :a) (catch Exception e :x))") "0/1/0")
(gate-check "a try without catch still errors"    (lv "(try (count :a) (finally 1))") "1/0/0")
(gate-check "thrown? style assertion warns"       (lv "(try (+ \"s\" 1) (catch ClassCastException e true))") "0/1/0")
(gate-check "a ^String hint only warns"           (lv "(fn [^String s] (+ s 1))") "0/1/0")
(gate-check "min beside a maybe-NaN number warns" (lv "(fn [x] (min x \"s\"))") "0/1/0")
(gate-check "min beside a literal number errors"  (lv "(min \"s\" 1)") "1/0/0")
(gate-check "min beside a literal NaN warns"      (lv "(min \"s\" ##NaN)") "0/1/0")
(gate-check "a var's value proves nothing"        (lv "(do (def v \"s\") (+ v 1))") "0/0/0")
(gate-check "a loop local recur rebinds is no error"
            (lv "(loop [x \"a\" i 0] (if (< i 1) (recur 1 (inc i)) (+ x 1)))") "0/0/0")
(gate-check "a dead hint is lint only"            (lv "(fn [^short n] n)") "0/0/1")

;; --- non-rebuilding check-form parity edge cases -----------------------------
;; Nested error order, dead branch suppression, HOFs, conj/into, struct/nilable
;; field lookups, and-chains, 3+/4+ numeric args, host-call return types, and
;; exact message/level/pos equality with infer-based checking.
(gate-check "nested + error order preserves inner-before-outer"
            (let ((ds (check-form U (anode "(+ :a (+ 1 :b))") #f)))
              (and (= 2 (jolt-count ds))
                   (gate-sub? (jolt-get (jolt-nth ds 0) (kw "msg") "") ":b")
                   (gate-sub? (jolt-get (jolt-nth ds 1) (kw "msg") "") ":a")))
            #t)
(gate-check "4-arg + flags bad 4th arg"           (lv "(+ 1 2 3 :k)") "1/0/0")
(gate-check "3-arg + flags bad 2nd arg"           (lv "(+ 1 \"s\" 3)") "1/0/0")
(gate-check "dead branch under folded pred silent"
            (lv "(let [x 5] (if (string? x) (+ x :k) (+ x 1)))") "0/0/0")
(gate-check "dead branch under literal false silent"
            (lv "(if false (+ 1 :k) (+ 1 2))") "0/0/0")
(gate-check "live branch under literal false checked"
            (lv "(if false (+ 1 2) (+ 1 :k))") "1/0/0")
(gate-check "fn arg to call downgrades to warn"   (lv "(foo (fn [] (count :a)))") "0/1/0")
(gate-check "and-chain narrows both conjuncts"
            (lv "(fn [x y] (if (and (string? x) (keyword? y)) (+ x y) 0))") "2/0/0")
(gate-check "struct field lookup flows type"      (lv "(let [m {:a \"s\"}] (+ (:a m) 1))") "1/0/0")
(gate-check "get lookup flows type"               (lv "(let [m {:a \"s\"}] (+ (get m :a) 1))") "1/0/0")
(gate-check "conj preserves vector elem type"     (lv "(+ (first (conj [:a] :b)) 1)") "1/0/0")
(gate-check "into preserves vector elem type"     (lv "(+ (first (into [:a] [:b])) 1)") "1/0/0")
(gate-check "union of non-numbers errors"         (lv "(fn [c] (+ (if c \"s\" :k) 1))") "1/0/0")
(gate-check "union with number accepted"          (lv "(fn [c] (+ (if c \"s\" 1) 1))") "0/0/0")
(gate-check "host-call string method flows :str"  (lv "(fn [s] (+ (.trim (str s)) 1))") "1/0/0")
(gate-check "host-call length flows :num"         (lv "(fn [s] (count (.length (str s))))") "1/0/0")
(gate-check "def with leaf init is empty"         (lv "(def leaf-only 42)") "0/0/0")
(gate-check "def with :meta-expr still checked"
            (lv "(def ^{:test (fn [] (+ 1 :k))} meta-checked 42)") "1/0/0")
(gate-check "defmacro body still checked"
            (lv "(defmacro bad-mac [] (+ 1 :k))") "1/0/0")

(set-record-shapes! U (jolt-hash-map))

;; --- check-walk vs infer diagnostic parity gate ------------------------------
;; `check-form` uses the dedicated non-rebuilding `check-walk`, while
;; `run-inference` with check-mode on (`(mk-env unit true strict?)`) still runs
;; the `infer`-based checker. Both walks implement the same typing, narrowing,
;; dead-arm, and diagnostic rules and must produce identical diagnostic vectors
;; (same msg, level, pos, fields, and order) in non-strict and strict mode, with
;; and without record-shapes / vtypes / rtenv installed.
(let ()
  (define new-unit   (var-deref "jolt.passes.types" "new-unit"))
  (define set-rtenv! (var-deref "jolt.passes.types" "set-rtenv!"))
  (define coerce-node (var-deref "jolt.ir" "coerce-node"))
  (define kw-usigs   (kw "user-sigs"))
  (define kw-actual  (kw "actual"))

  (define parity-shapes
    (jolt-hash-map
      "user/->P"
      (jolt-hash-map (kw "fields") (jolt-vector (kw "x") (kw "y") (kw "s") (kw "q"))
                     (kw "tags")   (jolt-vector jolt-nil "double" "str" "user/->Q")
                     (kw "type")   "user.P"
                     (kw "record") #t)
      "user/->Q"
      (jolt-hash-map (kw "fields") (jolt-vector (kw "k") (kw "n"))
                     (kw "tags")   (jolt-vector "kw" "num")
                     (kw "type")   "user.Q"
                     (kw "record") #t)
      "user/->DT"
      (jolt-hash-map (kw "fields") (jolt-vector (kw "a"))
                     (kw "tags")   (jolt-vector "str")
                     (kw "type")   "user.DT"
                     (kw "record") #f)))

  (define parity-vtypes
    (jolt-hash-map
      "user/v-num"    (kw "num")
      "user/v-str"    (kw "str")
      "user/v-kw"     (kw "kw")
      "user/v-vec"    (jolt-hash-map (kw "vec") (kw "str"))
      "user/v-struct" (jolt-hash-map (kw "struct")
                                     (jolt-hash-map (kw "a") (kw "str")
                                                    (kw "n") (kw "num")))))

  (define parity-rtenv
    (jolt-hash-map
      "user/ret-str" (kw "str")
      "user/ret-num" (kw "num")
      "user/ret-kw"  (kw "kw")))

  (define (make-unit cfg?)
    (let ((u (new-unit)))
      (when cfg?
        (set-record-shapes! u parity-shapes)
        (set-vtypes! u parity-vtypes)
        (set-rtenv! u parity-rtenv))
      u))

  (define (clear-usigs! u)
    (jolt-reset! (jolt-get u kw-usigs) (jolt-hash-map)))

  ;; Run check-form and check-mode run-inference on identical IR nodes and verify
  ;; exact diagnostic vector equality (msg, level, pos, fields, and order).
  ;; Returns total diagnostic count across the batch.
  (define (verify-parity-batch label items strict? cfg? reset-per-item?)
    (let ((u-check (make-unit cfg?))
          (u-infer (make-unit cfg?))
          (diffs 0)
          (non-empty 0)
          (total-diags 0))
      (set-check-mode! u-infer #t strict?)
      (for-each
        (lambda (item)
          (when (and strict? reset-per-item?)
            (clear-usigs! u-check)
            (clear-usigs! u-infer))
          (let* ((desc (car item))
                 (ir   (cdr item))
                 (d1   (check-form u-check ir strict?))
                 (_    (run-inference u-infer ir))
                 (d2   (take-diags! u-infer))
                 (c1   (jolt-count d1)))
            (when (> c1 0)
              (set! non-empty (+ non-empty 1))
              (set! total-diags (+ total-diags c1)))
            (unless (jolt= d1 d2)
              (set! diffs (+ diffs 1))
              (when (<= diffs 5)
                (printf "  PARITY DIFF [~a] ~a\n    check: ~a\n    infer: ~a\n"
                        label desc (jolt-pr-str d1) (jolt-pr-str d2))))))
        items)
      (gate-check (string-append "parity " label " (0 diffs)") diffs 0)
      (gate-check (string-append "parity " label " (non-empty diags observed)")
                  (> non-empty 0) #t)
      total-diags))

  ;; Curated diagnostic-rich snippets covering every typing, narrowing,
  ;; pred-fold, dead-arm, HOF, loop/recur, interop, record-shape, vtypes,
  ;; rtenv, strict user-fn, and diagnostic-level rule.
  (define parity-snippets
    '(;; core numeric & seq error domains + arity unrolling + nested order
      "(+ 1 :k)"
      "(+ 1 2)"
      "(+ 1 \"s\" 3)"
      "(+ 1 2 3 :k)"
      "(+ 1 2 3 4 :k \"s\")"
      "(+ :a (+ 1 :b))"
      "(do\n  (+ 1 :a)\n  (count 5)\n  (\"s\" 1))"
      "(+ \"s\")"
      "(* :k)"
      "(min \"s\")"
      "(max :k)"
      "(min \"s\" 1)"
      "(min \"s\" ##NaN)"
      "(fn [x] (min x \"s\"))"
      "(fn [x] (max \"s\" x))"
      "(count 5)"
      "(count :a)"
      "(count [1 2])"
      "(count (+ 1 2))"
      "(count (+ 1.0 2))"
      "(first 5)"
      "(rest :k)"
      "(next 42)"
      "(seq :k)"
      "(nth 5 0)"
      "(:k 5)"
      "(5 1)"
      "(\"s\" 1)"
      "(fn [c] ((if c 1 \"s\") 2))"
      "(fn [c] ((if c :k \"s\") 2))"
      "(+ 1 (count :k))"
      ;; let / letfn / do / throw / try / catch / finally
      "(let [x :k] (+ x 1))"
      "(let [x 1 y \"s\" x y] (+ x 1))"
      "(let [x \"s\"] (letfn [(a [n] (b n)) (b [n] (+ n x))] (a 1)))"
      "(let [a \"s\"] (letfn [(a [n] (+ a 1))] (a 1)))"
      "(do (+ 1 :k) (count :a) 2)"
      "(throw (ex-info \"boom\" {:a (+ 1 :k)}))"
      "(try (count :a) (catch Exception e :x))"
      "(try (count :a) (finally (count :b)))"
      "(try (+ \"s\" 1) (catch Exception e (+ 1 :k)) (finally (count 5)))"
      "(foo (fn [] (count :a)))"
      ;; if dead-branch folding & flow narrowing
      "(if true (+ 1 :k) (count 5))"
      "(if false (+ 1 :k) (+ 1 2))"
      "(if false (+ 1 2) (+ 1 :k))"
      "(if nil (+ 1 :k) (count :a))"
      "(let [x 5] (if (string? x) (+ x :k) (+ x 1)))"
      "(let [x 5] (if (number? x) (+ x 1) (+ x :k)))"
      "(let [x :k] (if (keyword? x) (+ x 1) (count 5)))"
      "(let [x nil] (if (nil? x) (+ 1 :k) (count 5)))"
      "(let [x nil] (if (some? x) (+ 1 :k) (count 5)))"
      "(let [x \"s\"] (if (seq? x) (+ 1 :k) (+ x 1)))"
      "(fn [x] (if (string? x) (+ x 1) 0))"
      "(fn [x] (if (string? x) 0 (+ x 1)))"
      "(fn [x] (if (keyword? x) (count x) 0))"
      "(fn [x] (if (number? x) (count x) 0))"
      "(fn [x] (if (double? x) (count x) 0))"
      "(fn [x y] (if (and (string? x) (keyword? y)) (+ x y) 0))"
      "(fn [^String s] (if (string? s) (+ s 1) (+ s 2)))"
      "(fn [c] (let [x (if c \"s\" :k)] (if (number? x) (count 5) (+ x 1))))"
      "(fn [c] (+ (if c \"s\" :k) 1))"
      "(fn [c] (+ (if c \"s\" 1) 1))"
      ;; HOFs, reduce fixpoint, nested reduce, conj/into, elem-fns, range
      "(mapv (fn [x] (+ x 1)) [:a :b])"
      "(mapv (fn [x] (+ x 1)) [1 2])"
      "(map (fn [x y] (+ x y)) [:a :b] [1 2])"
      "(filter (fn [x] (+ x 1)) [:a :b])"
      "(filterv (fn [x] true) [:a :b])"
      "(+ (first (filterv (fn [x] true) [:a :b])) 1)"
      "(+ (first (mapv (fn [x] (str x)) [1 2])) 1)"
      "(keep (fn [x] (+ x 1)) [\"s\"])"
      "(remove (fn [x] (count x)) [1 2])"
      "(run! (fn [x] (+ x 1)) [:a])"
      "(mapcat (fn [x] [(+ x 1)]) [:a])"
      "(reduce (fn [acc x] (+ acc x)) 0 [:a])"
      "(reduce (fn [acc x] (+ acc x)) \"s\" [1 2])"
      "(reduce (fn [acc x] (if x \"s\" acc)) \"a\" [1 2])"
      "(reduce (fn [acc x] (if x (foo x) acc)) \"a\" [1 2])"
      "(reduce (fn [a x] (reduce (fn [b y] (+ a b y)) \"s\" [:k])) \"t\" [1 2])"
      "(reduce (fn [a x] (+ a x)) 0 [:a] :extra)"
      "(+ (first (conj [:a] :b)) 1)"
      "(+ (first (into [:a] [:b])) 1)"
      "(+ (first (into [] [:a])) 1)"
      "(count (first (range 10)))"
      "(+ (second [\"a\" \"b\"]) 1)"
      "(+ (last [:a :b]) 1)"
      "(+ (peek [:a :b]) 1)"
      "(+ (nth [:a :b] 0) 1)"
      "(+ (rand-nth [:a :b]) 1)"
      ;; maps, structs, sets, depth cap, keyword/get lookup
      "(let [m {:a \"s\"}] (+ (:a m) 1))"
      "(let [m {:a \"s\"}] (+ (:a m :k) 1))"
      "(let [m {:a \"s\"}] (+ (:missing m :k) 1))"
      "(let [m {:a \"s\"}] (+ (get m :a) 1))"
      "(let [m {:a \"s\"}] (+ (get m :a :k) 1))"
      "(let [m {:a \"s\"}] (get m :a 0 :extra))"
      "(let [m {:a {:b {:c {:d {:e \"s\"}}}}}] (+ (:e (:d (:c (:b (:a m))))) 1))"
      "(+ #{:a :b} 1)"
      ;; loop / recur fixpoint, shadowing, nested loops/fns
      "(let [p \"s\"] (loop [p 3] (+ p 1)))"
      "(let [p 1] (loop [p \"s\" q (+ p 1)] q))"
      "(loop [x \"a\" i 0] (if (< i 1) (recur 1 (inc i)) (+ x 1)))"
      "(loop [x \"a\" i 0] (if (< i 1) (recur :k (inc i)) (+ x 1)))"
      "(loop [p (->P 1 2.0 \"s\" (->Q :k 1)) i 0] (if (< i 3) (recur (->P 2 3.0 \"t\" (->Q :k 2)) (inc i)) (+ p 1)))"
      "(loop [p (->P 1 2.0 \"s\" (->Q :k 1)) i 0] (if (< i 3) (recur [i] (inc i)) (+ p 1)))"
      "(loop [p (->P 1 2.0 \"s\" (->Q :k 1)) i 0] (if (< i 3) (do (loop [p [1] j 0] (if (< j 1) (recur [2] (inc j)) p)) (recur (->P 2 3.0 \"t\" (->Q :k 2)) (inc i))) (+ p 1)))"
      "(loop [p (->P 1 2.0 \"s\" (->Q :k 1)) i 0] (if (< i 3) (do ((fn [p] (if p (recur nil) p)) 1) (recur (->P 2 3.0 \"t\" (->Q :k 2)) (inc i))) (+ p 1)))"
      "(loop [x \"a\"] (if false (recur 1) (+ x 1)))"
      ;; fn hints, dead-hints, self-shadowing, rest-shadowing, ^:once
      "(fn [^String s] (+ s 1))"
      "(fn [^Keyword k] (count k))"
      "(fn [^short n] n)"
      "(let [f \"s\"] ((fn f [] (+ f 1))))"
      "(let [r \"s\"] ((fn [& r] (+ r 1)) 1))"
      "(let [p (->P 1 2.0 \"s\" (->Q :k 1))] (^:once fn [] (if (nil? p) (+ 1 :k) (+ (:s p) 1))))"
      ;; host-call, clojure.string, coerce, def, defmacro
      "(fn [s] (+ (.trim (str s)) 1))"
      "(fn [s] (count (.length (str s))))"
      "(fn [^String s] (+ (.toUpperCase s) 1))"
      "(fn [^Keyword k] (+ (.getName k) 1))"
      "(fn [s] (+ (clojure.string/upper-case s) 1))"
      "(let [c (char 97)] (if (number? c) (+ 1 :k) 0))"
      "(def leaf-only 42)"
      "(def bare-uninit)"
      "(def ^{:test (fn [] (+ 1 :k))} meta-checked 42)"
      "(defmacro bad-mac [] (+ 1 :k))"
      "(StringBuilder. (+ 1 :k))"
      ;; record shapes, nilable records, defrecord vs deftype pred-fold
      "(+ (->P 1 2.0 \"s\" (->Q :k 1)) 1)"
      "(+ (:s (->P 1 2.0 \"s\" (->Q :k 1))) 1)"
      "(count (:k (:q (->P 1 2.0 \"s\" (->Q :k 1)))))"
      "(count (:n (:q (->P 1 2.0 \"s\" (->Q :k 1)))))"
      "(fn [c] (let [p (if c (->P 1 2.0 \"s\" (->Q :k 1)) nil)] (if (some? p) (+ (:s p) 1) (+ (:s p) 1))))"
      "(fn [c] (let [p (if c (->P 1 2.0 \"s\" (->Q :k 1)) nil)] (if (nil? p) (+ 1 2) (+ (:s p) 1))))"
      "(fn [c] (let [p (if c (->P 1 2.0 \"s\" (->Q :k 1)) nil)] (if p (+ (:s p) 1) 0)))"
      "(let [p (->P 1 2.0 \"s\" (->Q :k 1))] (if (record? p) (+ 1 2) (+ 1 :k)))"
      "(let [p (->P 1 2.0 \"s\" (->Q :k 1))] (if (seq? p) (+ 1 :k) (+ 1 2)))"
      "(let [d (->DT \"s\")] (if (record? d) (+ 1 :k) (+ 1 2)))"
      "(let [d (->DT \"s\")] (if (seq? d) (+ 1 :k) (+ 1 2)))"
      ;; vtypes & rtenv (active when cfg? is true)
      "(v-num 1)"
      "(v-str 1)"
      "(+ v-str 1)"
      "(count v-num)"
      "(+ (first v-vec) 1)"
      "(+ (:a v-struct) 1)"
      "(count (:n v-struct))"
      "(+ (ret-str) 1)"
      "(count (ret-num))"
      "((ret-str) 1)"
      "(count (ret-kw))"
      ;; strict user-fn checking (within one form)
      "(do (defn f [x] (+ x 1)) (f :k))"
      "(do (defn g [x] x) (g 1 2))"
      "(do (defn h [x] (+ x 1)) (h 3))"
      "(do (defn rf [x] (+ x (rf x))) (rf :k))"
      "(do (if false (defn df [x] (+ x 1)) nil) (df :k))"
      "(do (defn ^:redef rf2 [x] (+ x 1)) (rf2 :k))"
      "(do (defn vf ([x] (+ x 1)) ([x y] (+ x y))) (vf :k))"
      "(do (defn already-bad [x] (do (+ 1 :a) (+ x 1))) (already-bad :k))"))

  (define snippet-items
    (map (lambda (s) (cons s (anode s))) parity-snippets))

  ;; Constructed IR nodes for pass/host shapes that plain source doesn't emit:
  ;; :host "get" lookup (2-arg & 3-arg), :rec-guard narrowing/folding,
  ;; :local :rec-hint, :fn :phints, :let-values, :coerce, and fallback :set-var.
  (define (local-ir nm)
    (jolt-hash-map (kw "op") (kw "local") (kw "name") nm))
  (define (plus-1-ir expr-ir)
    (jolt-hash-map (kw "op") (kw "invoke")
                   (kw "fn") (jolt-hash-map (kw "op") (kw "var")
                                            (kw "ns") "clojure.core" (kw "name") "+")
                   (kw "args") (jolt-vector expr-ir
                                            (jolt-hash-map (kw "op") (kw "const") (kw "val") 1))))
  (define (kw-get-ir k-kw target-ir)
    (jolt-hash-map (kw "op") (kw "invoke")
                   (kw "fn") (jolt-hash-map (kw "op") (kw "const") (kw "val") k-kw)
                   (kw "args") (jolt-vector target-ir)))
  (define (host-get-ir m-ir k-kw . opt-def)
    (jolt-hash-map (kw "op") (kw "invoke")
                   (kw "fn") (jolt-hash-map (kw "op") (kw "host") (kw "name") "get")
                   (kw "args") (if (null? opt-def)
                                   (jolt-vector m-ir (jolt-hash-map (kw "op") (kw "const") (kw "val") k-kw))
                                   (jolt-vector m-ir
                                                (jolt-hash-map (kw "op") (kw "const") (kw "val") k-kw)
                                                (car opt-def)))))
  (define (rec-guard-if-ir local-nm then-ir else-ir)
    (jolt-hash-map
      (kw "op") (kw "if")
      (kw "test") (jolt-hash-map
                    (kw "op") (kw "invoke")
                    (kw "fn") (jolt-hash-map (kw "op") (kw "var") (kw "ns") "jolt.host" (kw "name") "rec-type?")
                    (kw "args") (jolt-vector (local-ir local-nm)
                                             (jolt-hash-map (kw "op") (kw "const") (kw "val") "user.P"))
                    (kw "rec-guard") (jolt-vector "user/->P"))
      (kw "then") then-ir
      (kw "else") else-ir))

  (define constructed-items
    (list
      (cons "host-get 2-arg struct"
            (plus-1-ir (host-get-ir (anode "{:a \"s\"}") (kw "a"))))
      (cons "host-get 3-arg struct union"
            (plus-1-ir (host-get-ir (anode "{:a \"s\"}") (kw "a") (anode ":k"))))
      (cons "host-get 2-arg record"
            (plus-1-ir (host-get-ir (anode "(->P 1 2.0 \"s\" (->Q :k 1))") (kw "s"))))
      (cons "host-get fn-arg not caught"
            (host-get-ir (anode "{:a 1}") (kw "a") (anode "(fn [] (count :k))")))
      (cons "rec-guard narrows then branch"
            (jolt-hash-map
              (kw "op") (kw "fn")
              (kw "arities")
              (jolt-vector
                (jolt-hash-map (kw "params") (jolt-vector "p")
                               (kw "body") (rec-guard-if-ir "p" (plus-1-ir (local-ir "p"))
                                                                (plus-1-ir (local-ir "p")))))))
      (cons "rec-guard folds proven record"
            (jolt-hash-map
              (kw "op") (kw "let")
              (kw "bindings") (jolt-vector (jolt-vector "p" (anode "(->P 1 2.0 \"s\" (->Q :k 1))")))
              (kw "body") (rec-guard-if-ir "p" (anode "(+ 1 2)") (anode "(+ 1 :k)"))))
      (cons "local with :rec-hint"
            (plus-1-ir (jolt-hash-map (kw "op") (kw "local") (kw "name") "p" (kw "rec-hint") "user/->P")))
      (cons "fn arity with :phints"
            (jolt-hash-map
              (kw "op") (kw "fn")
              (kw "arities")
              (jolt-vector
                (jolt-hash-map (kw "params") (jolt-vector "p")
                               (kw "phints") (jolt-vector (jolt-vector "p" "user/->P"))
                               (kw "body") (jolt-hash-map
                                             (kw "op") (kw "do")
                                             (kw "statements") (jolt-vector (plus-1-ir (local-ir "p")))
                                             (kw "ret") (plus-1-ir (kw-get-ir (kw "s") (local-ir "p"))))))))
      (cons "let-values shadows outer local"
            (jolt-hash-map
              (kw "op") (kw "let")
              (kw "bindings") (jolt-vector (jolt-vector "x" (anode "\"s\"")))
              (kw "body") (jolt-hash-map (kw "op") (kw "let-values")
                                         (kw "names") (jolt-vector "x")
                                         (kw "init") (anode "(+ 1 :k)")
                                         (kw "body") (plus-1-ir (local-ir "x")))))
      (cons "let-values preserves unshadowed outer local"
            (jolt-hash-map
              (kw "op") (kw "let")
              (kw "bindings") (jolt-vector (jolt-vector "x" (anode "\"s\"")))
              (kw "body") (jolt-hash-map (kw "op") (kw "let-values")
                                         (kw "names") (jolt-vector "y")
                                         (kw "init") (anode "(+ 1 :k)")
                                         (kw "body") (plus-1-ir (local-ir "x")))))
      (cons "coerce :double walks expr"
            (coerce-node (kw "double") (anode "(+ 1 :k)")))
      (cons "coerce :long feeds count error"
            (jolt-hash-map (kw "op") (kw "invoke")
                           (kw "fn") (jolt-hash-map (kw "op") (kw "var") (kw "ns") "clojure.core" (kw "name") "count")
                           (kw "args") (jolt-vector (coerce-node (kw "long") (anode "x")))))
      (cons "fallback :set-var walks child"
            (jolt-hash-map (kw "op") (kw "set-var")
                           (kw "the-var") (jolt-hash-map (kw "op") (kw "the-var") (kw "ns") "user" (kw "name") "sink")
                           (kw "val") (anode "(+ 1 :k)")))))

  ;; Cross-form strict sequence: user-sigs accumulate across forms without reset.
  (define cross-form-items
    (map (lambda (s) (cons s (anode s)))
         '("(defn cf-add1 [x] (+ x 1))"
           "(cf-add1 :k)"
           "(cf-add1 1 2)"
           "(cf-add1 3)"
           "(cf-add1 \"s\")"
           "(defn cf-rec [x] (+ x (cf-rec x)))"
           "(cf-rec :k)"
           "(if false (defn cf-dead [x] (count x)) nil)"
           "(cf-dead 5)")))

  ;; Run snippets + constructed IR + cross-form sequence across all 4 modes.
  (let* ((d-ns-bare (verify-parity-batch "snippets/non-strict/bare" snippet-items #f #f #t))
         (d-st-bare (verify-parity-batch "snippets/strict/bare"     snippet-items #t #f #t))
         (d-ns-cfg  (verify-parity-batch "snippets/non-strict/cfg"  snippet-items #f #t #t))
         (d-st-cfg  (verify-parity-batch "snippets/strict/cfg"      snippet-items #t #t #t)))
    (gate-check "parity strict mode adds diags over non-strict" (> d-st-bare d-ns-bare) #t)
    (gate-check "parity cfg (shapes/vtypes/rtenv) adds diags over bare" (> d-ns-cfg d-ns-bare) #t)
    (gate-check "parity strict+cfg adds diags over strict/bare" (> d-st-cfg d-st-bare) #t))
  (for-each
    (lambda (mode)
      (let ((mlabel (car mode)) (strict? (cadr mode)) (cfg? (caddr mode)))
        (verify-parity-batch (string-append "constructed/" mlabel) constructed-items strict? cfg? #t)
        (when strict?
          (verify-parity-batch (string-append "cross-form/" mlabel) cross-form-items #t cfg? #f))))
    '(("non-strict/bare" #f #f)
      ("strict/bare"     #t #f)
      ("non-strict/cfg"  #f #t)
      ("strict/cfg"      #t #t)))

  ;; Fixed corpus parity: every analyzable form in test/chez/corpus.edn across
  ;; all 4 modes (non-strict/strict x bare/configured).
  (let* ((corpus (jolt-read-string
                   (call-with-input-file "test/chez/corpus.edn" get-string-all)))
         (n (jolt-count corpus))
         (ctx (make-analyze-ctx "user"))
         (corpus-items
           (let loop ((i 0) (acc '()))
             (if (= i n)
                 (reverse acc)
                 (let* ((row (jolt-nth corpus i))
                        (src (jolt-get row kw-actual jolt-nil)))
                   (if (string? src)
                       (let ((ir (guard (e (else #f)) (analyze ctx (jolt-ce-read src)))))
                         (loop (+ i 1) (if ir (cons (cons (format "corpus[~a]" i) ir) acc) acc)))
                       (loop (+ i 1) acc)))))))
    (gate-check "parity corpus analyzed >= 8000 forms" (>= (length corpus-items) 8000) #t)
    (for-each
      (lambda (mode)
        (verify-parity-batch (string-append "corpus/" (car mode))
                             corpus-items (cadr mode) (caddr mode) #t))
      '(("non-strict/bare" #f #f)
        ("strict/bare"     #t #f)
        ("non-strict/cfg"  #f #t)
        ("strict/cfg"      #t #t)))))

(gate-summary "infer")
