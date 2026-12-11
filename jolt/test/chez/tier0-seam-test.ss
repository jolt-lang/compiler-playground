;; tier0-seam-test.ss — tests for the Tier-0 seam, its compiled-only switch, and punt predicates.
;; Run: chez --script test/chez/tier0-seam-test.ss
(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0)
(define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred
    (set! fails (+ fails 1))
    (printf "FAIL: ~a\n" name)))

(define (stat-ref stats key)
  (let ((p (assq key stats))) (and p (cdr p))))

(define (reason-count stats key)
  (let* ((rs (stat-ref stats 'by-reason))
         (p (and rs (assq key rs))))
    (if p (cdr p) 0)))

(define (op-count stats key)
  (let* ((os (stat-ref stats 'by-op))
         (p (and os (assq key os))))
    (if p (cdr p) 0)))

;; --- 1. Tier-0 is on unless a harness forces the compiled back end --------
(define (with-tier0 val thunk)
  (parameterize ((t0-compiled-only (string=? val "0"))) (thunk)))

(ok "Tier-0 on by default" (t0-enabled?))
(ok "JOLT_TIER0 is not read" (begin (putenv "JOLT_TIER0" "0") (t0-enabled?)))
(with-tier0 "0" (lambda () (ok "t0-compiled-only -> off" (not (t0-enabled?)))))
(ok "t0-compiled-only is scoped" (t0-enabled?))

;; --- 2. Disabled path leaves stats untouched --------------------------------
(t0-stats-reset!)
(with-tier0 "0"
  (lambda ()
    (ok "disabled eval (+ 1 2) => 3" (equal? 3 (jolt-compile-eval "(+ 1 2)" "user")))
    (let ((s (jolt-tier0-stats)))
      (ok "disabled attempts == 0" (= 0 (stat-ref s 'attempts)))
      (ok "disabled punted == 0" (= 0 (stat-ref s 'punted)))
      (ok "disabled executed == 0" (= 0 (stat-ref s 'executed))))
    (let* ((ctx (make-analyze-ctx "user"))
           (node (jolt-ce-analyze ctx (jolt-ce-read "(+ 1 2)"))))
      (ok "direct jolt-tier0-try-eval returns t0-punt when disabled"
          (eq? t0-punt (jolt-tier0-try-eval node ctx "user" #f #f #f))))))

;; --- 3. Enabled path executes core IR ops and punts unsupported ops cleanly --
(t0-stats-reset!)
(with-tier0 "1"
  (lambda ()
    (ok "enabled eval (+ 1 2) => 3" (equal? 3 (jolt-compile-eval "(+ 1 2)" "user")))
    (ok "enabled eval def" (var-cell? (jolt-compile-eval "(def t0-seam-x 42)" "user")))
    (ok "enabled eval def value" (equal? 42 (jolt-compile-eval "t0-seam-x" "user")))
    (ok "enabled eval let" (equal? 15 (jolt-compile-eval "(let [a 10] (+ a 5))" "user")))
    (ok "enabled eval permanently punted ffi-layout"
        (pmap? (jolt-compile-eval "(jolt.ffi/__layout [:struct [[:x :int32]]])" "user")))
    (let ((s (jolt-tier0-stats)))
      (ok "enabled attempts == 5" (= 5 (stat-ref s 'attempts)))
      (ok "enabled executed == 4" (= 4 (stat-ref s 'executed)))
      (ok "enabled punted == 1" (= 1 (stat-ref s 'punted)))
      (ok "unsupported-op count == 1" (= 1 (reason-count s 'unsupported-op)))
      (ok "by-op ffi-layout == 1" (= 1 (op-count s 'ffi-layout))))))

;; --- 4. Mandatory punt predicates -------------------------------------------
(define set-trace-frames! (var-deref "jolt.backend-scheme" "set-trace-frames!"))
(define set-target!       (var-deref "jolt.backend-scheme" "set-target!"))

(with-tier0 "1"
  (lambda ()
    ;; trace-frames: Tier-0 executes under traced mode without punting (jolt-70)
    (t0-stats-reset!)
    (dynamic-wind
      (lambda () (set-trace-frames! #t))
      (lambda () (ok "trace-frames eval (+ 2 3) => 5" (equal? 5 (jolt-compile-eval "(+ 2 3)" "user"))))
      (lambda () (set-trace-frames! #f)))
    (let ((s (jolt-tier0-stats)))
      (ok "trace-frames does not punt" (= 0 (reason-count s 'trace-frames)))
      (ok "trace-frames executes on Tier-0" (= 1 (stat-ref s 'executed))))

    ;; aot-capture (non-tee: clojure.core/compile, jolt.loader, build-jolt) still punts
    (t0-stats-reset!)
    (let ((p (open-output-string)))
      (parameterize ((jolt-aot-capture p) (jolt-aot-tier0-tee #f))
        (jolt-compile-eval "(+ 2 3)" "user"))
      (ok "punt predicate: aot-capture" (= 1 (reason-count (jolt-tier0-stats) 'aot-capture)))
      (ok "aot-capture received emitted scm" (> (string-length (get-output-string p)) 0)))

    ;; aot-capture with jolt-aot-tier0-tee executes on Tier-0 AND tees emitted scm
    (t0-stats-reset!)
    (let ((p (open-output-string)))
      (parameterize ((jolt-aot-capture p) (jolt-aot-tier0-tee #t))
        (ok "tier0-tee eval (+ 2 3) => 5" (equal? 5 (jolt-compile-eval "(+ 2 3)" "user"))))
      (let ((s (jolt-tier0-stats)))
        (ok "tier0-tee does not punt on aot-capture" (= 0 (reason-count s 'aot-capture)))
        (ok "tier0-tee executes on Tier-0" (= 1 (stat-ref s 'executed)))
        (ok "tier0-tee wrote emitted scm" (> (string-length (get-output-string p)) 0))))

    ;; in-build
    (t0-stats-reset!)
    (parameterize ((jolt-check-in-build #t))
      (jolt-compile-eval "(+ 2 3)" "user"))
    (ok "punt predicate: in-build" (= 1 (reason-count (jolt-tier0-stats) 'in-build)))

    ;; *compile-files*
    (t0-stats-reset!)
    (let ((cf-cell (var-cell-lookup "clojure.core" "*compile-files*")))
      (dyn-with-frame (list (cons cf-cell #t))
        (lambda () (jolt-compile-eval "(+ 2 3)" "user"))))
    (ok "punt predicate: compile-files" (= 1 (reason-count (jolt-tier0-stats) 'compile-files)))

    ;; direct-linking
    (t0-stats-reset!)
    (jolt-compile-eval "(binding [*compiler-options* {:direct-linking true}] (eval '(+ 2 3)))" "user")
    (ok "punt predicate: direct-linking" (= 1 (reason-count (jolt-tier0-stats) 'direct-linking)))

    ;; debug-locals
    (t0-stats-reset!)
    (let ((orig jolt-debug-locals-on?))
      (dynamic-wind
        (lambda () (set! jolt-debug-locals-on? #t))
        (lambda () (jolt-compile-eval "(+ 2 3)" "user"))
        (lambda () (set! jolt-debug-locals-on? orig))))
    (ok "punt predicate: debug-locals" (= 1 (reason-count (jolt-tier0-stats) 'debug-locals)))

    ;; keep-frames
    (t0-stats-reset!)
    (let ((orig jolt-keep-frames-on?))
      (dynamic-wind
        (lambda () (set! jolt-keep-frames-on? #t))
        (lambda () (jolt-compile-eval "(+ 2 3)" "user"))
        (lambda () (set! jolt-keep-frames-on? orig))))
    (ok "punt predicate: keep-frames" (= 1 (reason-count (jolt-tier0-stats) 'keep-frames)))

    ;; profile
    (t0-stats-reset!)
    (let ((orig sa-profile-on?))
      (dynamic-wind
        (lambda () (set! sa-profile-on? #t))
        (lambda () (jolt-compile-eval "(+ 2 3)" "user"))
        (lambda () (set! sa-profile-on? orig))))
    (ok "punt predicate: profile" (= 1 (reason-count (jolt-tier0-stats) 'profile)))

    ;; gambit-target (direct call: emitting gambit Scheme into Chez eval is not needed)
    (t0-stats-reset!)
    (let* ((ctx (make-analyze-ctx "user"))
           (node (jolt-ce-analyze ctx (jolt-ce-read "(+ 2 3)"))))
      (dynamic-wind
        (lambda () (set-target! (keyword #f "gambit")))
        (lambda ()
          (ok "gambit-target returns t0-punt"
              (eq? t0-punt (jolt-tier0-try-eval node ctx "user" #f #f #f))))
        (lambda () (set-target! (keyword #f "chez")))))
    (ok "punt predicate: gambit-target" (= 1 (reason-count (jolt-tier0-stats) 'gambit-target)))))

;; --- 5. Seam invariants on Tier-0 -----------------------------------------
(with-tier0 "1"
  (lambda ()
    ;; hc-probe-expansions: top-level non-do macro expands exactly once
    (jolt-compile-eval "(def t0-mac-cnt (atom 0))" "user")
    (jolt-compile-eval "(defmacro t0-once-mac [x] (swap! t0-mac-cnt inc) `(+ ~x 1))" "user")
    (ok "non-do macro evaluates correctly" (equal? 42 (jolt-compile-eval "(t0-once-mac 41)" "user")))
    (ok "hc-probe-expansions prevents double macro expansion"
        (equal? 1 (jolt-compile-eval "@t0-mac-cnt" "user")))

    ;; jolt-name-frame is NOT active during runtime execution
    (let ((n (string->number (jolt-str-render-one (jolt-compile-eval "(gensym \"\")" "user")))))
      (ok "runtime gensym draws from process counter (< 2^42)" (and n (< n (expt 2 42)))))

    ;; jolt-eval-site-armed / ce-form-site preserved on sited load-string throw
    (let* ((ex-data-fn (var-deref "clojure.core" "ex-data"))
           (ed-got
             (guard (e (#t (ex-data-fn (jolt-unwrap-throw e))))
               (jolt-compile-eval "(load-string \"\\n(def t0-bad (/ 1 0))\")" "user")
               #f)))
      (ok "sited def throw reports :clojure.error/line 2 on Tier-0"
          (and (pmap? ed-got) (equal? 2 (jolt-get ed-got (keyword "clojure.error" "line") #f))))
      (ok "sited def throw reports :clojure.error/column 13 on Tier-0"
          (and (pmap? ed-got) (equal? 13 (jolt-get ed-got (keyword "clojure.error" "column") #f)))))

    ;; jolt-analyze-emit-form hook observes punted forms without re-analyzing
    (let ((seen '())
          (real-emit jolt-analyze-emit-form))
      (jolt-compile-eval "(reset! t0-mac-cnt 0)" "user")
      (dynamic-wind
        (lambda ()
          (set! jolt-analyze-emit-form
                (lambda (form ns)
                  (let ((scm (real-emit form ns)))
                    (set! seen (cons scm seen))
                    scm))))
        (lambda ()
          (ok "hooked eval on Tier-0 => 10"
              (equal? 10 (jolt-compile-eval "(t0-once-mac 9)" "user"))))
        (lambda () (set! jolt-analyze-emit-form real-emit)))
      (ok "jolt-analyze-emit-form hook saw punted form" (= 1 (length seen)))
      (ok "hooked punt did not double-expand macro"
          (equal? 1 (jolt-compile-eval "@t0-mac-cnt" "user"))))

    ;; Non-punt thunk return runs via ce-run-thunk with form/outer forwarded,
    ;; site cell armed->unarmed, and aot-capture disabled during execution.
    (let ((orig-try ce-tier0-try-eval)
          (got-form #f)
          (got-outer #f)
          (armed-in-thunk 'unset)
          (site-in-thunk #f)
          (cap-in-thunk 'unset))
      (dynamic-wind
        (lambda ()
          (set! ce-tier0-try-eval
                (lambda (node ctx ns armed form outer)
                  (set! got-form form)
                  (set! got-outer outer)
                  (lambda ()
                    (set! armed-in-thunk (jolt-eval-site-armed))
                    (let ((c (jolt-eval-site-cell)))
                      (set! site-in-thunk (and c (unbox c))))
                    (set! cap-in-thunk (jolt-aot-capture))
                    99))))
        (lambda ()
          (let ((cell (box 777))
                (p (open-output-string)))
            (parameterize ((jolt-eval-site-armed #t)
                           (jolt-eval-site-cell cell)
                           (jolt-aot-capture p))
              (ok "non-punt thunk return value"
                  (equal? 99 (jolt-compile-eval "(+ 1 2)" "user"))))
            (ok "non-punt thunk receives form" (cseq? got-form))
            (ok "non-punt thunk receives outer (#f for plain form)" (eq? #f got-outer))
            (ok "ce-run-thunk disarms jolt-eval-site-armed inside thunk" (eq? #f armed-in-thunk))
            (ok "ce-run-thunk sets eval-site cell to ce-form-site" (equal? 0 site-in-thunk))
            (ok "ce-run-thunk disables jolt-aot-capture inside thunk" (eq? #f cap-in-thunk))
            (ok "non-punt thunk writes nothing to aot-capture" (= 0 (string-length (get-output-string p))))))
        (lambda () (set! ce-tier0-try-eval orig-try))))

    ;; Lazy jolt-name-frame + ce-form-hash + ce-form-name-base parity & determinism
    (let* ((called 0)
           (f (make-lazy-jolt-name-frame (lambda () (set! called (+ called 1)) (expt 2 42)))))
      (parameterize ((jolt-name-frame f))
        ;; Lexical slots 6 and 7 start from 0 and must not force base computation.
        (ok "lazy frame slot 6 starts at 1 without forcing" (equal? 1 (jolt-name-frame-next! 6)))
        (ok "lazy frame slot 7 starts at 1 without forcing" (equal? 1 (jolt-name-frame-next! 7)))
        (ok "lazy frame stays unforced after slots 6..7" (= 0 called))
        ;; First use of slots 0..5 forces once and offsets correctly.
        (ok "lazy frame slot 5 forces base + 1" (equal? (+ (expt 2 42) 1) (jolt-name-frame-next! 5)))
        (ok "lazy frame slot 0 starts at base + 1" (equal? (+ (expt 2 42) 1) (jolt-name-frame-next! 0)))
        (ok "lazy frame slot 1 starts at base + 2^18 + 1"
            (equal? (+ (expt 2 42) 262145) (jolt-name-frame-next! 1)))
        (ok "lazy frame thunk invoked exactly once" (= 1 called))))

    (let ((ok-hash #t) (ok-base #t))
      (for-each
        (lambda (src)
          (let ((form (jolt-ce-read src)))
            (unless (= (ce-form-hash form) (jolt-hash form))
              (set! ok-hash #f))))
        '("(defn foo [x y] (+ x y))"
          "(defrecord R [a b] P (m [_] {:k [1 2 3] :s #{:a :b} :e () :n nil :t true :f false :c \\a}))"
          "(let [{:keys [a b c d e f g h i j]} m] [a b c d e f g h i j])"
          "()"))
      (ok "ce-form-hash matches jolt-hash across nested Clojure forms" ok-hash)
      (for-each
        (lambda (h)
          (let ((t1 (make-hashtable string-hash string=?))
                (t2 (make-hashtable string-hash string=?)))
            (for-each
              (lambda (_)
                (unless (= (parameterize ((jolt-form-occurrences t1))
                             (jolt-form-name-base h "user" "x:"))
                           (ce-form-name-base h "user" "x:" t2))
                  (set! ok-base #f))
                (unless (= (parameterize ((jolt-form-occurrences t1))
                             (jolt-form-name-base h "user" ""))
                           (ce-form-name-base h "user" "" t2))
                  (set! ok-base #f)))
              '(0 1))))
        '(0 1 -1 65535 -65536 2147483647 -2147483648))
      (ok "ce-form-name-base matches jolt-form-name-base on boundary hashes" ok-base))

    ;; Macro probe skips form hashing on non-macros and macros that do not mint names,
    ;; forces form hashing when a macro expansion mints a gensym, and stays deterministic
    ;; on repeated loads of gensym-minting do-macros.
    (let ((hash-calls 0)
          (no-mint-calls #f)
          (mint-calls #f)
          (orig-fh ce-form-hash))
      (jolt-compile-eval "(defmacro t0-plain-mac [x] `(+ ~x 2))" "user")
      (jolt-compile-eval "(defmacro t0-gensym-do-mac [x] (let [g (gensym \"t0g\")] `(do (def ~g ~x) '~g)))" "user")
      (dynamic-wind
        (lambda ()
          (set! ce-form-hash (lambda (x) (set! hash-calls (+ hash-calls 1)) (orig-fh x))))
        (lambda ()
          (ce-expand-to-top-do (jolt-ce-read "(def t0-no-hash 1)") "user")
          (ce-expand-to-top-do (jolt-ce-read "(+ 1 2)") "user")
          (ce-expand-to-top-do (jolt-ce-read "(t0-plain-mac 3)") "user")
          (set! no-mint-calls hash-calls)
          (ce-expand-to-top-do (jolt-ce-read "(t0-gensym-do-mac 3)") "user")
          (set! mint-calls (- hash-calls no-mint-calls)))
        (lambda () (set! ce-form-hash orig-fh)))
      (ok "ce-expand-to-top-do skips form hashing when no probe name is minted" (= 0 no-mint-calls))
      (ok "ce-expand-to-top-do hashes form when a macro expansion mints a gensym" (> mint-calls 0))
      (let ((sym1 #f)
            (sym-second #f)
            (sym2 #f))
        (parameterize ((jolt-form-occurrences (make-hashtable string-hash string=?)))
          (set! sym1 (jolt-compile-eval-form (jolt-ce-read "(t0-gensym-do-mac 7)") "user"))
          (set! sym-second (jolt-compile-eval-form (jolt-ce-read "(t0-gensym-do-mac 7)") "user")))
        (parameterize ((jolt-form-occurrences (make-hashtable string-hash string=?)))
          (set! sym2 (jolt-compile-eval-form (jolt-ce-read "(t0-gensym-do-mac 7)") "user")))
        (ok "gensym-minting do-macro mints deterministic name across fresh loads"
            (and (symbol-t? sym1)
                 (symbol-t? sym2)
                 (string=? (symbol-t-name sym1) (symbol-t-name sym2))))
        (ok "gensym-minting do-macro mints distinct names for repeated forms in one load"
            (and (symbol-t? sym1)
                 (symbol-t? sym-second)
                 (not (string=? (symbol-t-name sym1) (symbol-t-name sym-second)))))))))

;; --- IR op coverage ----------------------------------------------------------
;; jolt.ir/node-ops is the IR's own list of ops. Each must be compiled by Tier-0
;; (t0-handled-ops) or deliberately punted (t0-allowed-punt-ops); a handled op the
;; IR no longer has is stale.
(let* ((ir-ops (map (lambda (k) (string->symbol (keyword-t-name k)))
                    (seq->list (var-deref "jolt.ir" "node-ops"))))
       (unplaced (filter (lambda (op) (not (or (memq op t0-handled-ops)
                                               (memq op t0-allowed-punt-ops))))
                         ir-ops))
       (stale (filter (lambda (op) (not (memq op ir-ops))) t0-handled-ops)))
  (ok (format "every jolt.ir/node-ops op is handled or punted by Tier-0 (unplaced: ~s)" unplaced)
      (null? unplaced))
  (ok (format "every Tier-0 handled op is a jolt.ir/node-ops op (stale: ~s)" stale)
      (null? stale)))

;; --- a protocol fn's dispatch keeps a site cache --------------------------------
;; defprotocol's method body, (protocol-dispatch1 "ns/P" "m" x), runs on Tier-0
;; through a per-site cache (t0-pic-dispatch-proc): a host value is keyed by its
;; type, a record without its own impl by its descriptor, and an extension after
;; the cache filled (a jolt-proto-epoch bump) is the impl the next call takes.
(define (ev s) (jolt-compile-eval s "user"))
(ev "(defprotocol T0Pic (t0pic [x]))")
(ev "(extend-protocol T0Pic String (t0pic [_] :string) nil (t0pic [_] :nil) Long (t0pic [_] :long) Object (t0pic [_] :object))")
(ev "(defrecord T0PicR [a])")
(ok "pic: a string, nil, a long, a record through the Object default"
    (equal? (ev "(pr-str (vec (for [x [\"a\" nil 1 (->T0PicR 1) \"b\" nil 2]] (t0pic x))))")
            "[:string :nil :long :object :string :nil :long]"))
(ok "pic: a warm site takes the impl extended after it filled"
    (equal? (ev "(do (dotimes [_ 3000] (t0pic \"a\")) (extend-protocol T0Pic String (t0pic [_] :string2)) (t0pic \"a\"))")
            (ev ":string2")))
(ok "pic: a record extended after the site filled"
    (equal? (ev "(do (dotimes [_ 3000] (t0pic (->T0PicR 1))) (extend-protocol T0Pic T0PicR (t0pic [_] :rec)) (t0pic (->T0PicR 1)))")
            (ev ":rec")))
(ok "pic: more types than the cache holds still answer each"
    (equal? (ev "(pr-str (vec (for [_ (range 3) x [\"a\" nil 1 (->T0PicR 1) 1.5 :k true]] (t0pic x))))")
            (ev "(pr-str (vec (apply concat (repeat 3 [:string2 :nil :long :rec :object :object :object]))))")))

;; --- a fn that builds a reify tiers up --------------------------------------------
;; The reify's layout is a load-time-value a tier-up may run again
;; (t0-repeatable-ltv?); any other load-time-value keeps its fn on Tier-0.
(ev "(defprotocol T0RA (t0ra [x]))")
(ev "(defprotocol T0RB (t0rb [x]))")
(ev "(defn t0-mk-reify [a] (reify T0RA (t0ra [_] a) T0RB (t0rb [_] (inc a))))")
(ev "(defn t0-mk-ltv [a] [(jolt.host/load-time-value (atom 0)) a])")
;; Each loop's own tier-up counts as in the control; the fn it calls adds one more.
(define (tiered-by src)
  (let ((before t0-stat-tiered)) (ev src) (- t0-stat-tiered before)))
(ev "(defn t0-mk-plain [a] [a])")
(let ((control (tiered-by "(dotimes [i 3000] (t0-mk-plain i))"))
      (reify-d (tiered-by "(dotimes [i 3000] (t0-mk-reify i))"))
      (ltv-d (tiered-by "(dotimes [i 3000] (t0-mk-ltv i))")))
  (ok (format "control: a plain fn tiers up (~a)" control) (>= control 1))
  (ok (format "reify: a fn building one tiers up (~a vs control ~a)" reify-d control) (= reify-d control))
  (ok (format "ltv: a fn holding another load-time-value stays on Tier-0 (~a vs control ~a)" ltv-d control)
      (= ltv-d (- control 1)))
  (ok "reify: its instances answer after the tier-up"
      (equal? (ev "(pr-str [(t0ra (t0-mk-reify 1)) (t0rb (t0-mk-reify 1)) (satisfies? T0RA (t0-mk-reify 2))])")
              "[1 2 true]"))
  (ok "ltv: its value is still the one load-time value"
      (eq? (ev "(first (t0-mk-ltv 1))") (ev "(first (t0-mk-ltv 2))"))))

;; --- the specializer reaches code Tier-0 ran -------------------------------------
;; A deftype method Tier-0 made tiers up counting its protocol sites under its
;; own registry name, so the specializer recompiles it from the source its
;; tier-up registered and installs it where the Tier-0 closure was. Its guard
;; still takes another type's impl.
(set-guarded-inline-flag! #t)
(set-specialize-flag! #t)
(ev "(defprotocol SpIn (sp-in [x]))")
(ev "(deftype SpB [v] SpIn (sp-in [_] v))")
(ev "(deftype SpC [v] SpIn (sp-in [_] (* 2 v)))")
(ev "(defprotocol SpOut (sp-out [x]))")
(ev "(deftype SpA [b] SpOut (sp-out [_] (sp-in b)))")
(ev "(def sp-a (->SpA (->SpB 7)))")
(let ((before (hashtable-size spec-proc-owner)))
  (ev "(dotimes [_ 200000] (sp-out sp-a))")
  (ok (format "spec: a Tier-0 deftype method is recompiled (~a owner(s))"
              (- (hashtable-size spec-proc-owner) before))
      (> (hashtable-size spec-proc-owner) before))
  (ok "spec: the recompiled method answers as before" (equal? 7 (ev "(sp-out sp-a)")))
  (ok "spec: its guard takes another type's impl" (equal? 14 (ev "(sp-out (->SpA (->SpC 7)))"))))
(set-specialize-flag! #f)

;; --- a warm protocol site makes no full lookups ------------------------------------
;; protocol-resolve walks the registry by name; a site's cache (Tier-0's
;; t0-pic-dispatch-proc, and the compiled emit-pic-call a tier-up keeps the cells
;; for: hoist.clj *hot-unit*) answers a warm call on a string without it. Counted,
;; so it holds whatever the machine's speed.
(define pr-orig protocol-resolve)
(define pr-count 0)
(set! protocol-resolve (lambda (p m o) (set! pr-count (+ pr-count 1)) (pr-orig p m o)))
(define (resolves-in src)
  (set! pr-count 0) (ev src) pr-count)
(ev "(defprotocol PicH (pich [x]))")
(ev "(extend-protocol PicH String (pich [_] 1))")
(ev "(defn pic-call [s] (pich s))")
(resolves-in "(dotimes [_ 50] (pic-call \"a\"))")
(let ((n (resolves-in "(dotimes [_ 200] (pic-call \"a\"))")))
  (ok (format "pic: a warm Tier-0 site on a string makes no full lookups (~a)" n) (= n 0)))
(resolves-in "(dotimes [_ 5000] (pic-call \"a\"))")
(let ((n (resolves-in "(dotimes [_ 5000] (pic-call \"a\"))")))
  (ok (format "pic: the same site tiered up makes none either (~a)" n) (= n 0)))
(set! protocol-resolve pr-orig)

;; --- a hot loop on Tier-0 runs there and tiers up --------------------------------
;; A failed tier-up is guarded (t0-guard-compile) and a Tier-0 compile error punts
;; to the compiler, so either leaves the right answer and only the counters show
;; it: a t0-osr built with the wrong arity once failed every loop OSR silently.
(let* ((s0 (jolt-tier0-stats))
       (failed0 t0-stat-tier-failed)
       (tiered0 t0-stat-tiered)
       (v (ev "(loop [i 0 acc 0] (if (< i 200000) (recur (inc i) (+ acc i)) acc))"))
       (s1 (jolt-tier0-stats)))
  (ok "osr: the loop answers" (equal? v 19999900000))
  (ok "osr: it ran on Tier-0" (= (stat-ref s1 'punted) (stat-ref s0 'punted)))
  (ok (format "osr: it tiered up (~a)" (- t0-stat-tiered tiered0)) (> t0-stat-tiered tiered0))
  (ok "osr: no tier-up failed" (= t0-stat-tier-failed failed0)))

;; --- .jirc IR capture & replay name-frame sentinel ---------------------------
;; Units whose lazy name frame was never forced during capture must record #f
;; (never base 0). Replaying them keeps lexical slots 6..7 usable, refuses any
;; slot 0..5 minting instead of silently colliding on base 0, and forced units
;; preserve distinct per-form bases >= 2^42 across encode/decode/replay.
(load "host/chez/loader.ss")
(let* ((capture-units
         (lambda (srcs)
           (jolt-with-form-occurrences
             (lambda ()
               (let ((ircap (vector '() #f)))
                 (parameterize ((jolt-ir-capture ircap))
                   (for-each (lambda (s) (jolt-compile-eval-form (jolt-ce-read s) "user")) srcs))
                 (and (not (vector-ref ircap 1))
                      (reverse (vector-ref ircap 0))))))))
       (unforced-units (capture-units '("(def t0-jirc-unforced-a 1)"
                                        "(def t0-jirc-unforced-b 2)")))
       (forced-units (capture-units '("(fn [x] (+ x 1))"
                                      "(fn [x] (+ x 1))"))))
  (ok "jirc capture: unforced units captured" (and (list? unforced-units) (= 2 (length unforced-units))))
  (ok "jirc capture: unforced units record #f name-base (not 0)"
      (and (list? unforced-units)
           (eq? #f (vector-ref (car unforced-units) 3))
           (eq? #f (vector-ref (cadr unforced-units) 3))))
  (ok "jirc capture: forced anon-fn units record distinct bases >= 2^42"
      (and (list? forced-units)
           (= 2 (length forced-units))
           (let ((b1 (vector-ref (car forced-units) 3))
                 (b2 (vector-ref (cadr forced-units) 3)))
             (and (integer? b1) (exact? b1) (>= b1 (expt 2 42))
                  (integer? b2) (exact? b2) (>= b2 (expt 2 42))
                  (not (= b1 b2))))))
  ;; Payload encode/decode round-trip & base-0 rejection
  (let* ((all-units (append unforced-units forced-units))
         (pw (jirc-encode-payload '() all-units))
         (dec (and pw (jirc-decode-payload (vector-ref pw 0) 0 (vector-ref pw 1))))
         (dec-units (and dec (cdr dec))))
    (ok "jirc encode/decode round-trips unforced (#f) and forced bases"
        (and (list? dec-units)
             (= 4 (length dec-units))
             (eq? #f (vector-ref (list-ref dec-units 0) 3))
             (eq? #f (vector-ref (list-ref dec-units 1) 3))
             (= (vector-ref (car forced-units) 3) (vector-ref (list-ref dec-units 2) 3))
             (= (vector-ref (cadr forced-units) 3) (vector-ref (list-ref dec-units 3) 3))))
    ;; Wire-level decode rejects nb = 0 (and nb < -1) and decodes -1 as #f
    (let ((make-raw-nb-payload
            (lambda (nb-val)
              (let ((w (jirc-make-writer 64)))
                (jirc-w-varint! w 1)
                (jirc-w-utf8! w "user")
                (jirc-w-varint! w 0)
                (jirc-w-varint! w 0)
                (jirc-w-varint! w 0)
                (jirc-w-varint! w 1)
                (jirc-w-u8! w 0)
                (jirc-w-varint! w 0)
                (jirc-w-varint! w 0)
                (jirc-w-u8! w 0)
                (jirc-w-svarint! w nb-val)
                (jirc-w-u8! w jirc-tag-nil)
                (jirc-decode-payload (vector-ref w 0) 0 (vector-ref w 1))))))
      (ok "jirc decode rejects wire nb = 0" (eq? #f (make-raw-nb-payload 0)))
      (ok "jirc decode rejects wire nb = -2" (eq? #f (make-raw-nb-payload -2)))
      (let ((d-unforced (make-raw-nb-payload -1)))
        (ok "jirc decode maps wire nb = -1 to #f"
            (and (pair? d-unforced)
                 (= 1 (length (cdr d-unforced)))
                 (eq? #f (vector-ref (cadr d-unforced) 3))))))
    (let* ((u0 (car unforced-units))
           (bad-zero (vector (vector-ref u0 0) (vector-ref u0 1) (vector-ref u0 2) 0 (vector-ref u0 4)))
           (bad-neg1 (vector (vector-ref u0 0) (vector-ref u0 1) (vector-ref u0 2) -1 (vector-ref u0 4)))
           (bad-neg2 (vector (vector-ref u0 0) (vector-ref u0 1) (vector-ref u0 2) -2 (vector-ref u0 4))))
      (ok "jirc encode rejects base 0" (eq? #f (jirc-encode-payload '() (list bad-zero))))
      (ok "jirc encode rejects negative base -1" (eq? #f (jirc-encode-payload '() (list bad-neg1))))
      (ok "jirc encode rejects negative base -2" (eq? #f (jirc-encode-payload '() (list bad-neg2))))
      (ok "aot-replay-ir-units! rejects base 0 unit"
          (guard (e (#t (and (who-condition? e)
                             (eq? (condition-who e) 'aot-replay-ir-units!))))
            (aot-replay-ir-units! (list bad-zero))
            #f)))
    ;; Normal replay of decoded unforced units succeeds
    (ok "aot-replay-ir-units! succeeds for unforced units that do not mint slots 0..5"
        (and (list? dec-units)
             (begin
               (aot-replay-ir-units! (list (list-ref dec-units 0) (list-ref dec-units 1)))
               (and (equal? 1 (ev "t0-jirc-unforced-a"))
                    (equal? 2 (ev "t0-jirc-unforced-b"))))))
    ;; Unforced unit replay allows lexical slots 6..7, but raises on any slot 0..5 mint
    (when (list? dec-units)
      (let ((orig-try ce-tier0-try-eval)
            (s6 #f) (s7 #f) (slot-refused #t))
        (dynamic-wind
          (lambda ()
            (set! ce-tier0-try-eval
                  (lambda (node ctx ns armed form outer)
                    (set! s6 (jolt-name-frame-next! 6))
                    (set! s7 (jolt-name-frame-next! 7))
                    (lambda () #f))))
          (lambda ()
            (aot-replay-ir-units! (list (list-ref dec-units 0))))
          (lambda () (set! ce-tier0-try-eval orig-try)))
        (ok "unforced replay frame allows lexical slots 6..7 from 1"
            (and (equal? 1 s6) (equal? 1 s7)))
        (for-each
          (lambda (slot)
            (let ((raised? #f))
              (dynamic-wind
                (lambda ()
                  (set! ce-tier0-try-eval
                        (lambda (node ctx ns armed form outer)
                          (jolt-name-frame-next! slot)
                          (lambda () #f))))
                (lambda ()
                  (guard (e (#t (set! raised? (and (who-condition? e)
                                                   (eq? (condition-who e) 'aot-replay-ir-units!)))))
                    (aot-replay-ir-units! (list (list-ref dec-units 0)))))
                (lambda () (set! ce-tier0-try-eval orig-try)))
              (unless raised? (set! slot-refused #f))))
          '(0 1 2 3 4 5))
        (ok "unforced replay frame refuses minting from any slot 0..5" slot-refused))
      ;; Concrete failure scenario: replaying a real anon-fn IR node under an unforced
      ;; (#f) frame cannot silently mint jfn$user/$1; it raises instead and registers nothing.
      (let* ((fn-u (list-ref dec-units 2))
             (unforced-fn-u (vector (vector-ref fn-u 0) (vector-ref fn-u 1)
                                    (vector-ref fn-u 2) #f (vector-ref fn-u 4)))
             (registered '())
             (orig-reg image-register-fn-class!)
             (raised? #f))
        (dynamic-wind
          (lambda ()
            (set! image-register-fn-class!
                  (lambda (nm cls)
                    (set! registered (cons nm registered))
                    (orig-reg nm cls))))
          (lambda ()
            (guard (e (#t (set! raised? (and (who-condition? e)
                                             (eq? (condition-who e) 'aot-replay-ir-units!)))))
              (aot-replay-ir-units! (list unforced-fn-u))))
          (lambda () (set! image-register-fn-class! orig-reg)))
        (ok "replaying anon-fn IR under unforced (#f) frame raises instead of colliding on base 0"
            (and raised? (null? registered))))
      ;; Forced anon-fn units replay cleanly with distinct slot-5 names (no collision)
      (let ((seen-names '())
            (orig-reg image-register-fn-class!))
        (dynamic-wind
          (lambda ()
            (set! image-register-fn-class!
                  (lambda (nm cls)
                    (set! seen-names (cons nm seen-names))
                    (orig-reg nm cls))))
          (lambda ()
            (aot-replay-ir-units! (list (list-ref dec-units 2) (list-ref dec-units 3))))
          (lambda () (set! image-register-fn-class! orig-reg)))
        (ok "replaying two forced anon-fn units registers distinct fn names"
            (and (= 2 (length seen-names))
                 (not (string=? (car seen-names) (cadr seen-names)))))))))

(printf "tier0-seam: ~a checks, ~a failure(s)\n" total fails)
(exit (if (= fails 0) 0 1))
