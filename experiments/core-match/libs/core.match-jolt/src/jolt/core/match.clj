(ns jolt.core.match
  "A Jolt-native backend for clojure.core.match that replaces JVM
  exception-based backtracking (try/catch + throw backtrack) with Chez Scheme
  one-shot escape continuations (call/1cc / jolt.continuations/call-cc) and
  Jolt-tailored DAG optimizations.

  Reuses clojure.core.match's entire pattern matrix parser, Maranget decision
  tree compiler, and pattern extensions (regex, array, binary, :guard, :or,
  :only, :as, :seq, :<<), replacing only the DAG-to-Clojure code emitter."
  (:require [clojure.core.match :as m]
            [clojure.core.match.protocols :as mp]
            [clojure.walk :as walk]
            [jolt.continuations :as cont]
            [jolt.scheme :as scm]))

;; Direct handle to Chez Scheme's native one-shot escape continuation primitive.
;; Safe here because the continuation symbol is a macro-private gensym that
;; never escapes to user code, is invoked at most once, and only within its own
;; dynamic extent on the capturing thread/fiber.
(scm/defsfn call-1cc "call/1cc")

;; Unique sentinel used by the :per-switch strategy so no user return value
;; (including nil or false) can ever collide with a backtrack signal.
(def ^{:doc "Internal sentinel object for per-switch continuation backtracking."}
  backtrack-sentinel (Object.))

(def ^:dynamic *strategy*
  "Compilation strategy for continuation-based backtracking:
    :chez-opt            (default) Optimized DAG emitter + sunk Chez call/1cc:
                         proven-ILookup/map? propagation, :only key-count check,
                         occurrence CSE & LeafNode binding reuse, coalesced case
                         & vector-length dispatch, rest-vector subvec elision,
                         and single-FailNode splicing.
    :chez-single-escape  Unoptimized DAG + single Chez call/1cc per match (v1).
    :letcc-single-escape Unoptimized DAG + single jolt.continuations/call-cc.
    :chez-per-switch     Direct 1-to-1 replacement of try/catch with call/1cc.
    :letcc-per-switch    Direct 1-to-1 replacement of try/catch with call-cc."
  :chez-opt)

;; -----------------------------------------------------------------------------
;; DAG node predicates & helpers

(defn- fail-node?   [node] (instance? clojure.core.match.FailNode node))
(defn- leaf-node?   [node] (instance? clojure.core.match.LeafNode node))
(defn- bind-node?   [node] (instance? clojure.core.match.BindNode node))
(defn- switch-node? [node] (instance? clojure.core.match.SwitchNode node))

(defn- literal-pattern? [p] (instance? clojure.core.match.LiteralPattern p))
(defn- map-pattern?     [p] (instance? clojure.core.match.MapPattern p))
(defn- vector-pattern?  [p] (instance? clojure.core.match.VectorPattern p))
(defn- guard-pattern?   [p] (instance? clojure.core.match.GuardPattern p))

(defn- can-backtrack?
  "True if evaluating `node` can ever reach a FailNode that escapes `node`."
  [node]
  (cond
    (leaf-node? node)   false
    (fail-node? node)   true
    (bind-node? node)   (can-backtrack? (:node node))
    (switch-node? node) (can-backtrack? (:default node))
    :else               true))

(defn- cases-can-backtrack? [cases]
  (boolean (some (fn [[_ act]] (can-backtrack? act)) cases)))

(defn- pattern-test-expr [occurrence pattern]
  (if (instance? clojure.core.match.protocols.IPatternCompile pattern)
    (mp/to-source* pattern occurrence)
    (m/to-source pattern occurrence)))

(defn- leaf-expr [{:keys [value bindings]}]
  (if (seq bindings)
    (let [bindings (remove (fn [[sym _]] (= sym '_)) bindings)]
      (if (seq bindings)
        `(let [~@(apply concat bindings)]
           ~value)
        value))
    value))

(defn- wrap-bind [occurrence form]
  (if-let [bind-expr (-> occurrence meta :bind-expr)]
    `(let [~occurrence ~bind-expr]
       ~form)
    form))

;; -----------------------------------------------------------------------------
;; Strategy 1 (v1): Unoptimized single-escape continuation

(defn- emit-single-escape [node done-k tail?]
  (cond
    (leaf-node? node)
    (let [expr (leaf-expr node)]
      (if (or tail? (nil? done-k))
        expr
        `(~done-k ~expr)))

    (fail-node? node)
    (if (or tail? (nil? done-k))
      `(throw (Exception. "No match found."))
      nil)

    (bind-node? node)
    `(let [~@(:bindings node)]
       ~(emit-single-escape (:node node) done-k tail?))

    (switch-node? node)
    (let [{:keys [occurrence cases default]} node
          backtracks? (cases-can-backtrack? cases)]
      (cond
        (not backtracks?)
        (let [clauses (mapcat (fn [[pat act]]
                                [(pattern-test-expr occurrence pat)
                                 (emit-single-escape act done-k tail?)])
                              cases)]
          (wrap-bind occurrence
                     `(cond ~@clauses
                            :else ~(emit-single-escape default done-k tail?))))

        (fail-node? default)
        (let [clauses (mapcat (fn [[pat act]]
                                [(pattern-test-expr occurrence pat)
                                 (emit-single-escape act done-k tail?)])
                              cases)]
          (wrap-bind occurrence
                     (if tail?
                       `(cond ~@clauses
                              :else (throw (Exception. "No match found.")))
                       `(cond ~@clauses))))

        :else
        (let [clauses (mapcat (fn [[pat act]]
                                [(pattern-test-expr occurrence pat)
                                 (emit-single-escape act done-k false)])
                              cases)]
          `(do
             ~(wrap-bind occurrence `(cond ~@clauses))
             ~(emit-single-escape default done-k tail?)))))

    :else
    (throw (ex-info "Unknown core.match DAG node" {:node node}))))

(defn- tree-needs-escape? [node]
  (cond
    (leaf-node? node)   false
    (fail-node? node)   false
    (bind-node? node)   (tree-needs-escape? (:node node))
    (switch-node? node) (or (cases-can-backtrack? (:cases node))
                            (tree-needs-escape? (:default node))
                            (boolean (some (fn [[_ act]] (tree-needs-escape? act))
                                           (:cases node))))
    :else               true))

(defn- emit-single-escape-root [node cont-fn-sym]
  (if (tree-needs-escape? node)
    (let [done-k (gensym "match-done-")]
      `(~cont-fn-sym
         (fn [~done-k]
           ~(emit-single-escape node done-k true))))
    (emit-single-escape node nil true)))

;; -----------------------------------------------------------------------------
;; Strategy 2: Per-SwitchNode continuation (direct 1-to-1 swap for try/catch)

(defn- emit-per-switch [node cont-fn-sym bt-k]
  (cond
    (leaf-node? node)
    (leaf-expr node)

    (fail-node? node)
    (if bt-k
      `(~bt-k backtrack-sentinel)
      `(throw (Exception. "No match found.")))

    (bind-node? node)
    `(let [~@(:bindings node)]
       ~(emit-per-switch (:node node) cont-fn-sym bt-k))

    (switch-node? node)
    (let [{:keys [occurrence cases default]} node
          local-bt (gensym "bt-")
          res-sym  (gensym "mr-")
          clauses  (mapcat (fn [[pat act]]
                             [(pattern-test-expr occurrence pat)
                              (emit-per-switch act cont-fn-sym local-bt)])
                           cases)
          cond-form (wrap-bind occurrence
                               `(cond ~@clauses
                                      :else (~local-bt backtrack-sentinel)))]
      `(let [~res-sym (~cont-fn-sym
                        (fn [~local-bt]
                          ~cond-form))]
         (if (identical? ~res-sym backtrack-sentinel)
           ~(emit-per-switch default cont-fn-sym bt-k)
           ~res-sym)))

    :else
    (throw (ex-info "Unknown core.match DAG node" {:node node}))))

;; -----------------------------------------------------------------------------
;; Strategy 3 (default): Optimized DAG + sunk Chez call/1cc emitter
;;
;; Implements 6 general optimizations over core.match's decision DAG:
;;   1. Proven ILookup/map? tracking: (or (map? x) (instance? ILookup x)) at
;;      entry and bare (get m k ...) on every inner lookup & leaf binding.
;;   2. :only key-set specialization: (and (map? m) (== (count m) n) (contains? ...))
;;      instead of allocating a closure + (.keySet m) + set equality.
;;   3. Occurrence CSE + LeafNode binding reuse (nth, get, subvec).
;;   4. Coalescing adjacent SwitchNodes on the same occurrence:
;;      - Literal chains -> single `case` (keywords/strings/chars/booleans) or
;;        hoisted `cond`, merging duplicate literal branches in order.
;;      - Exact-length VectorPattern chains -> single (if (vector? v) (case (count v) ...)).
;;   5. Single-FailNode / atomic-leaf splicing + sunk call/1cc:
;;      splices fallbacks when there is <=1 FailNode or an atomic LeafNode, and
;;      sinks call/1cc below non-backtracking outer guards (e.g. vector? / map?).
;;   6. Rest-vector prefix subvec elision: eliminates (subvec v 0 n) and its
;;      redundant (and (vector? sub) (== (count sub) n)) check when `sub` is
;;      only indexed via (nth sub i).

;; --- 3a. Expression canonicalization & fact-aware rewriting ---

(defn- val-at-if-form?
  "Matches core.match's val-at-expr expansion:
   (if (clojure.core/instance? clojure.lang.ILookup m) (clojure.core/get m k ...) (clojure.core.match/val-at* m k ...))"
  [expr]
  (and (seq? expr)
       (= 'if (first expr))
       (= 4 (count expr))
       (let [[_ test then _else] expr]
         (and (seq? test)
              (= 'clojure.core/instance? (first test))
              (= 'clojure.lang.ILookup (second test))
              (seq? then)
              (= 'clojure.core/get (first then))
              (= (nth test 2) (second then))))))

(defn- simplify-expr-with-facts
  "Simplify a pure occurrence/binding expression using proven facts:
   - Rewrite val-at-expr on a proven ILookup to bare (clojure.core/get ...).
   - Rewrite (nth sub i) on an elided prefix-subvec alias to (nth vec i).
   - Substitute CSE-bound occurrence symbols."
  [expr facts]
  (let [expr (if (and (val-at-if-form? expr)
                      (contains? (:ilookup facts) (second (nth expr 2))))
               (nth expr 2)
               expr)
        expr (if (and (seq? expr)
                      (= 'clojure.core/nth (first expr))
                      (= 3 (count expr)))
               (let [[_ v idx] expr]
                 (if-let [orig (get (:subvec-alias facts) v)]
                   (list 'clojure.core/nth orig idx)
                   expr))
               expr)]
    expr))

(defn- canonical-key
  "Return a canonical CSE key for pure occurrence expressions, or nil."
  [expr]
  (cond
    (symbol? expr)
    [:sym expr]

    (and (seq? expr) (= 'clojure.core/nth (first expr)) (= 3 (count expr))
         (symbol? (second expr)) (integer? (nth expr 2)))
    [:nth (second expr) (nth expr 2)]

    (and (seq? expr) (= 'clojure.core/get (first expr))
         (symbol? (second expr))
         (or (= 3 (count expr)) (= 4 (count expr))))
    (let [m (second expr)
          k (nth expr 2)]
      (when (or (keyword? k) (string? k) (number? k) (boolean? k) (char? k))
        (if (= 4 (count expr))
          [:get3 m k (nth expr 3)]
          [:get2 m k])))

    (and (seq? expr) (= 'clojure.core/subvec (first expr))
         (symbol? (second expr))
         (or (= 3 (count expr)) (= 4 (count expr))))
    (if (= 4 (count expr))
      [:subvec3 (second expr) (nth expr 2) (nth expr 3)]
      [:subvec2 (second expr) (nth expr 2)])

    :else nil))

(defn- ocr-canonical-key
  "Canonical key identifying what a SwitchNode's occurrence evaluates to."
  [occurrence facts]
  (if-let [be (-> occurrence meta :bind-expr)]
    (canonical-key (simplify-expr-with-facts be facts))
    [:sym occurrence]))

(defn- resolve-occurrence
  "Resolve `occurrence` under `facts`. Returns [sym-to-use bind-pair-or-nil updated-facts]."
  [occurrence facts]
  (if-let [raw-be (-> occurrence meta :bind-expr)]
    (let [be  (simplify-expr-with-facts raw-be facts)
          ck  (canonical-key be)]
      (if-let [existing (and ck (get (:cse facts) ck))]
        [existing nil facts]
        [occurrence
         [occurrence be]
         (if ck
           (assoc-in facts [:cse ck] occurrence)
           facts)]))
    [occurrence nil facts]))

;; --- 3b. Pattern recognition helpers ---

(defn- case-safe-literal?
  "True for literals where Clojure's `case` matches with identical semantics to `=`.
   Excludes numbers (where (= 0 0N) is true but `case` distinguishes them),
   nil, and local-variable references."
  [pat]
  (and (literal-pattern? pat)
       (not (:local (meta (:l pat))))
       (let [v (:l pat)]
         (or (keyword? v) (string? v) (char? v) (boolean? v)))))

(defn- static-literal?
  "True for any non-local LiteralPattern."
  [pat]
  (and (literal-pattern? pat)
       (not (:local (meta (:l pat))))))

(defn- only-guard-keys
  "If `pat` is the GuardPattern injected by core.match for (:only [...]),
   return the set of literal keys; otherwise nil."
  [pat]
  (when (and (guard-pattern? pat)
             (= 1 (count (:gs pat))))
    (let [g (first (:gs pat))]
      (when (and (seq? g)
                 (= 'clojure.core/fn (first g))
                 (= 3 (count g))
                 (vector? (second g))
                 (= 1 (count (second g))))
        (let [param (first (second g))
              body  (nth g 2)]
          (when (and (seq? body)
                     (= 'clojure.core/= (first body))
                     (= 3 (count body)))
            (let [[_ lhs rhs] body]
              (when (and (seq? lhs)
                         (= '.keySet (first lhs))
                         (= param (second lhs))
                         (set? rhs))
                rhs))))))))

(defn- plain-exact-vector-pattern?
  "True for a standard IPersistentVector exact-length VectorPattern at offset 0."
  [pat]
  (and (vector-pattern? pat)
       (= :clojure.core.match/vector (:t pat))
       (not (:rest? pat))
       (zero? (:offset pat))
       (integer? (:size pat))))

(defn- plain-rest-vector-pattern?
  "True for a standard IPersistentVector rest VectorPattern (>= size) at offset 0."
  [pat]
  (and (vector-pattern? pat)
       (= :clojure.core.match/vector (:t pat))
       (:rest? pat)
       (zero? (:offset pat))
       (integer? (:size pat))))

(defn- elidable-prefix-subvec?
  "True if `occurrence` is `(subvec orig 0 n)` where `facts` already proved
   `orig` is a vector of count >= n, and `node` never uses `occurrence` directly
   as a value (only via `(nth occurrence i)`)."
  [occurrence pat action facts]
  (when-let [be (-> occurrence meta :bind-expr)]
    (when (and (seq? be)
               (= 'clojure.core/subvec (first be))
               (= 4 (count be))
               (zero? (nth be 2))
               (integer? (nth be 3))
               (plain-exact-vector-pattern? pat)
               (= (nth be 3) (:size pat)))
      (let [orig (second be)
            n    (nth be 3)
            min-len (get (:vec-min-len facts) orig)]
        (when (and min-len (>= min-len n))
          ;; Verify `occurrence` is not captured as a direct value in LeafNode bindings/value.
          (letfn [(direct-use? [nd]
                    (cond
                      (leaf-node? nd)
                      (let [found (volatile! false)]
                        (walk/postwalk
                          (fn [x]
                            (when (= x occurrence)
                              (vreset! found true))
                            x)
                          (:value nd))
                        (or @found
                            (some (fn [[_ rhs]]
                                    (and (not (and (seq? rhs)
                                                   (= 'clojure.core/nth (first rhs))
                                                   (= occurrence (second rhs))))
                                         (let [f (volatile! false)]
                                           (walk/postwalk #(do (when (= % occurrence) (vreset! f true)) %) rhs)
                                           @f)))
                                  (:bindings nd))))
                      (fail-node? nd) false
                      (bind-node? nd) (direct-use? (:node nd))
                      (switch-node? nd)
                      (or (direct-use? (:default nd))
                          (some (fn [[_ a]] (direct-use? a)) (:cases nd)))
                      :else true))]
            (when-not (direct-use? action)
              orig)))))))

;; --- 3c. DAG transformations: FailNode counting, splicing, coalescing ---

(defn- atomic-leaf?
  "True if `node` is a LeafNode with no bindings and an atomic constant/symbol value."
  [node]
  (and (leaf-node? node)
       (empty? (:bindings node))
       (let [v (:value node)]
         (or (symbol? v) (keyword? v) (number? v)
             (string? v) (boolean? v) (char? v) (nil? v)))))

(defn- count-escaping-fails
  "Count how many FailNode leaves inside `node` can escape `node`."
  [node]
  (cond
    (leaf-node? node)   0
    (fail-node? node)   1
    (bind-node? node)   (count-escaping-fails (:node node))
    (switch-node? node)
    (let [in-cases (reduce + 0 (map (fn [[_ a]] (count-escaping-fails a)) (:cases node)))]
      (if (zero? in-cases)
        (count-escaping-fails (:default node))
        ;; Any escaping fail in `cases` transfers to `default`; if `default` can
        ;; itself fail, count the escaping fails in `default`.
        (count-escaping-fails (:default node))))
    :else 2))

(defn- opt-seq-try? [n] (and (map? n) (= :seq-try (:opt-tag n))))

(defn- count-direct-fails
  "Count raw FailNode leaves reachable in `node` without crossing an inner non-Fail default."
  [node]
  (cond
    (leaf-node? node)   0
    (fail-node? node)   1
    (bind-node? node)   (count-direct-fails (:node node))
    (opt-seq-try? node) (count-direct-fails (:second node))
    (switch-node? node)
    (if (fail-node? (:default node))
      (+ (reduce + 0 (map (fn [[_ a]] (count-direct-fails a)) (:cases node)))
         1)
      (count-direct-fails (:default node)))
    :else 2))

(defn- splice-fail
  "Replace every escaping FailNode in `node` with `replacement`."
  [node replacement]
  (cond
    (leaf-node? node)   node
    (fail-node? node)   replacement
    (bind-node? node)   (m/bind-node (:bindings node) (splice-fail (:node node) replacement))
    (opt-seq-try? node) (assoc node :second (splice-fail (:second node) replacement))
    (switch-node? node)
    (if (fail-node? (:default node))
      (m/switch-node (:occurrence node)
                     (mapv (fn [[p a]] [p (splice-fail a replacement)]) (:cases node))
                     replacement)
      (m/switch-node (:occurrence node)
                     (:cases node)
                     (splice-fail (:default node) replacement)))
    :else node))

(defn- combine-seq-nodes
  "Combine two sequential fallback nodes `a` then `b` (run `a`; if it fails, run `b`).
   When `a` has at most 1 direct FailNode (or `b` is an atomic leaf), splices `b`
   directly with zero code bloat; otherwise returns a `[:seq-try a b]` node."
  [a b]
  (cond
    (fail-node? a) b
    (fail-node? b) a
    (not (can-backtrack? a)) a
    (or (<= (count-direct-fails a) 1) (atomic-leaf? b))
    (splice-fail a b)
    :else
    {:opt-tag :seq-try :first a :second b}))

(defn- opt-can-backtrack? [node]
  (cond
    (opt-seq-try? node) (opt-can-backtrack? (:second node))
    :else               (can-backtrack? node)))

;; --- 3d. Coalescing adjacent SwitchNodes on the same occurrence ---

(defn- collect-literal-chain
  "If `node` starts a chain of >=2 SwitchNodes testing the same canonical occurrence
   against static literals, return {:occurrence :ck :groups [[lit [act ...]] ...] :default :all-case-safe?}.
   Otherwise nil."
  [node facts]
  (when (and (switch-node? node)
             (every? (fn [[p _]] (static-literal? p)) (:cases node)))
    (let [ck0 (ocr-canonical-key (:occurrence node) facts)]
      (when ck0
        (loop [cur node
               lit-order []
               lit-acts {}
               n-switches 0
               all-case? true]
          (if (and (switch-node? cur)
                   (= ck0 (ocr-canonical-key (:occurrence cur) facts))
                   (every? (fn [[p _]] (static-literal? p)) (:cases cur)))
            (let [[order' acts' case?']
                  (reduce (fn [[ord am cs?] [p a]]
                            (let [v (:l p)]
                              [(if (contains? am v) ord (conj ord v))
                               (update am v (fnil conj []) a)
                               (and cs? (case-safe-literal? p))]))
                          [lit-order lit-acts all-case?]
                          (:cases cur))]
              (recur (:default cur) order' acts' (inc n-switches) case?'))
            (when (or (>= n-switches 2)
                      (and (= n-switches 1) (> (count lit-order) 1)))
              {:occurrence (:occurrence node)
               :ck ck0
               :groups (mapv (fn [v] [v (get lit-acts v)]) lit-order)
               :default cur
               :all-case-safe? all-case?})))))))

(defn- collect-exact-vector-chain
  "If `node` starts a chain of >=2 exact-length IPersistentVector SwitchNodes on
   the same occurrence, return {:occurrence :groups [[len [act ...]] ...] :default}."
  [node facts]
  (when (and (switch-node? node)
             (= 1 (count (:cases node)))
             (plain-exact-vector-pattern? (ffirst (:cases node))))
    (let [ck0 (ocr-canonical-key (:occurrence node) facts)]
      (when ck0
        (loop [cur node
               len-order []
               len-acts {}
               n-switches 0]
          (if (and (switch-node? cur)
                   (= 1 (count (:cases cur)))
                   (= ck0 (ocr-canonical-key (:occurrence cur) facts))
                   (plain-exact-vector-pattern? (ffirst (:cases cur))))
            (let [[p a] (first (:cases cur))
                  sz (:size p)]
              (recur (:default cur)
                     (if (contains? len-acts sz) len-order (conj len-order sz))
                     (update len-acts sz (fnil conj []) a)
                     (inc n-switches)))
            (when (>= n-switches 2)
              {:occurrence (:occurrence node)
               :groups (mapv (fn [sz] [sz (get len-acts sz)]) len-order)
               :default cur})))))))

(defn- collect-map-chain
  "If `node` starts a chain of >=2 MapPattern SwitchNodes on the same occurrence,
   return {:occurrence :acts [act ...] :default}."
  [node facts]
  (when (and (not m/*match-lookup*)
             (switch-node? node)
             (= 1 (count (:cases node)))
             (map-pattern? (ffirst (:cases node))))
    (let [ck0 (ocr-canonical-key (:occurrence node) facts)]
      (when ck0
        (loop [cur node
               acts []]
          (if (and (switch-node? cur)
                   (= 1 (count (:cases cur)))
                   (= ck0 (ocr-canonical-key (:occurrence cur) facts))
                   (map-pattern? (ffirst (:cases cur))))
            (recur (:default cur) (conj acts (second (first (:cases cur)))))
            (when (>= (count acts) 2)
              {:occurrence (:occurrence node)
               :acts acts
               :default cur})))))))

;; --- 3e. Optimized pattern test emission ---

(defn- opt-pattern-test [ocr pat facts]
  (cond
    ;; Optimization 1: fast map? short-circuit before ILookup check
    (and (map-pattern? pat) (not m/*match-lookup*))
    `(or (clojure.core/map? ~ocr)
         (clojure.core/instance? clojure.lang.ILookup ~ocr))

    ;; Optimization 2: :only key-set check without closure or .keySet
    (only-guard-keys pat)
    (let [ks (only-guard-keys pat)]
      `(clojure.core/and
         (clojure.core/map? ~ocr)
         (clojure.core/== (clojure.core/count ~ocr) ~(count ks))
         ~@(map (fn [k] `(clojure.core/contains? ~ocr ~k)) ks)))

    ;; Fast keyword/boolean/char/string equality via identical? for keywords
    (and (literal-pattern? pat)
         (not (:local (meta (:l pat))))
         (keyword? (:l pat)))
    `(clojure.core/identical? ~ocr ~(:l pat))

    :else
    (pattern-test-expr ocr pat)))

(defn- enrich-facts-for-pattern [facts ocr pat]
  (cond
    (map-pattern? pat)
    (update facts :ilookup conj ocr)

    (plain-exact-vector-pattern? pat)
    (-> facts
        (update :vectors conj ocr)
        (assoc-in [:vec-min-len ocr] (:size pat)))

    (plain-rest-vector-pattern? pat)
    (-> facts
        (update :vectors conj ocr)
        (update-in [:vec-min-len ocr] (fn [old] (max (or old 0) (:size pat)))))

    ;; If ocr matched a non-not-found literal or not= :clojure.core.match/not-found
    (and (literal-pattern? pat) (not= (:l pat) :clojure.core.match/not-found))
    (update facts :present conj ocr)

    (and (guard-pattern? pat) (= 1 (count (:gs pat))))
    ;; Any guard that passed could still have been passed :not-found only if the
    ;; user wrote e.g. keyword?; don't assume present blindly unless not= check.
    facts

    :else facts))

(defn- opt-leaf-expr [{:keys [value bindings]} facts]
  (if (seq bindings)
    (let [cleaned
          (keep (fn [[sym rhs]]
                  (when (not= sym '_)
                    (let [rhs' (simplify-expr-with-facts rhs facts)
                          ck   (canonical-key rhs')
                          opt-rhs
                          (or (and ck (get (:cse facts) ck))
                              ;; Reuse 3-arg (get m k :not-found) for 2-arg (get m k)
                              (when (and ck (= :get2 (first ck)))
                                (let [[_ m k] ck]
                                  (when-let [s3 (get (:cse facts) [:get3 m k :clojure.core.match/not-found])]
                                    (if (contains? (:present facts) s3)
                                      s3
                                      `(if (clojure.core/identical? ~s3 :clojure.core.match/not-found)
                                         nil
                                         ~s3)))))
                              rhs')]
                      [sym opt-rhs])))
                bindings)]
      (if (seq cleaned)
        `(let [~@(apply concat cleaned)]
           ~value)
        value))
    value))

;; --- 3f. Sunk-continuation emitter ---

(declare emit-opt)

(defn- emit-with-sunk-escape
  "Emit `body-fn` (fn [done-k] ...) followed by `default-node` on backtrack.
   If we already have an enclosing `done-k`, reuses it directly; otherwise
   captures a fresh Chez `call/1cc` RIGHT HERE (sunk below outer guards!)."
  [emit-cases-fn default-node facts done-k tail?]
  (if done-k
    `(do
       ~(emit-cases-fn done-k)
       ~(emit-opt default-node facts done-k tail?))
    (let [fresh-k (gensym "match-done-")]
      `(call-1cc
         (fn [~fresh-k]
           (do
             ~(emit-cases-fn fresh-k)
             ~(emit-opt default-node facts fresh-k true)))))))

(defn- emit-opt [node facts done-k tail?]
  (cond
    ;; --- LeafNode ---
    (leaf-node? node)
    (let [expr (opt-leaf-expr node facts)]
      (if (or tail? (nil? done-k))
        expr
        `(~done-k ~expr)))

    ;; --- FailNode ---
    (fail-node? node)
    (if (or tail? (nil? done-k))
      `(throw (Exception. "No match found."))
      nil)

    ;; --- BindNode ---
    (bind-node? node)
    `(let [~@(:bindings node)]
       ~(emit-opt (:node node) facts done-k tail?))

    ;; --- Synthetic sequential fallback node from coalescing ---
    (opt-seq-try? node)
    (let [{:keys [first second]} node]
      (emit-with-sunk-escape
        (fn [k] (emit-opt first facts k false))
        second
        facts
        done-k
        tail?))

    ;; --- SwitchNode ---
    (switch-node? node)
    (or
      ;; Optimization 1b: Coalesced MapPattern chain on the same occurrence
      (when-let [{:keys [occurrence acts default]} (collect-map-chain node facts)]
        (let [[ocr bind-pair facts'] (resolve-occurrence occurrence facts)
              combined  (reduce combine-seq-nodes acts)
              map-facts (update facts' :ilookup conj ocr)
              wrap-let  (fn [body] (if bind-pair `(let ~bind-pair ~body) body))
              test-expr `(or (clojure.core/map? ~ocr)
                             (clojure.core/instance? clojure.lang.ILookup ~ocr))]
          (wrap-let
            (cond
              (not (opt-can-backtrack? combined))
              `(if ~test-expr
                 ~(emit-opt combined map-facts done-k tail?)
                 ~(emit-opt default facts' done-k tail?))

              (fail-node? default)
              (if (or tail? (nil? done-k))
                `(if ~test-expr
                   ~(emit-opt combined map-facts done-k true)
                   (throw (Exception. "No match found.")))
                `(when ~test-expr
                   ~(emit-opt combined map-facts done-k false)))

              (and (atomic-leaf? default) (nil? done-k) tail?)
              (let [def-val (opt-leaf-expr default facts')
                    spliced (combine-seq-nodes combined default)]
                `(if ~test-expr
                   ~(emit-opt spliced map-facts nil true)
                   ~def-val))

              :else
              (emit-with-sunk-escape
                (fn [k]
                  `(when ~test-expr
                     ~(emit-opt combined map-facts k false)))
                default
                facts'
                done-k
                tail?)))))

      ;; Optimization 4B: Coalesced exact-length VectorPattern chain
      (when-let [{:keys [occurrence groups default]} (collect-exact-vector-chain node facts)]
        (let [[ocr bind-pair facts'] (resolve-occurrence occurrence facts)
              combined-groups
              (mapv (fn [[sz acts]]
                      [sz (reduce combine-seq-nodes acts)])
                    groups)
              any-bt? (some (fn [[_ act]] (opt-can-backtrack? act)) combined-groups)
              atomic-def? (and (atomic-leaf? default) (nil? done-k) tail?)
              wrap-let (fn [body] (if bind-pair `(let ~bind-pair ~body) body))]
          (wrap-let
            (cond
              ;; None of the length arms can backtrack: zero call/1cc!
              (not any-bt?)
              (let [def-expr (emit-opt default facts' done-k tail?)
                    arms (mapcat (fn [[sz act]]
                                   [sz (emit-opt act
                                                 (-> facts'
                                                     (update :vectors conj ocr)
                                                     (assoc-in [:vec-min-len ocr] sz))
                                                 done-k
                                                 tail?)])
                                 combined-groups)]
                `(if (clojure.core/vector? ~ocr)
                   (case (clojure.core/count ~ocr)
                     ~@arms
                     ~def-expr)
                   ~def-expr))

              ;; Atomic default (e.g. `:else e`) and no enclosing done-k:
              ;; sink call/1cc INSIDE `(if (vector? ocr) ...)` AND splice `default`
              ;; into arms that only need it so non-vectors never touch call/1cc!
              atomic-def?
              (let [def-val (opt-leaf-expr default facts')
                    arms (mapcat (fn [[sz act]]
                                   (let [arm-facts (-> facts'
                                                       (update :vectors conj ocr)
                                                       (assoc-in [:vec-min-len ocr] sz))
                                         spliced (combine-seq-nodes act default)]
                                     [sz (emit-opt spliced arm-facts nil true)]))
                                 combined-groups)]
                `(if (clojure.core/vector? ~ocr)
                   (case (clojure.core/count ~ocr)
                     ~@arms
                     ~def-val)
                   ~def-val))

              ;; General case: some arm backtracks to non-atomic default.
              :else
              (emit-with-sunk-escape
                (fn [k]
                  (let [arms (mapcat (fn [[sz act]]
                                       [sz (emit-opt act
                                                     (-> facts'
                                                         (update :vectors conj ocr)
                                                         (assoc-in [:vec-min-len ocr] sz))
                                                     k
                                                     false)])
                                     combined-groups)]
                    `(when (clojure.core/vector? ~ocr)
                       (case (clojure.core/count ~ocr)
                         ~@arms
                         nil))))
                default
                facts'
                done-k
                tail?)))))

      ;; Optimization 4A: Coalesced literal SwitchNode chain
      (when-let [{:keys [occurrence groups default all-case-safe?]} (collect-literal-chain node facts)]
        (let [[ocr bind-pair facts'] (resolve-occurrence occurrence facts)
              combined-groups
              (mapv (fn [[lit acts]]
                      [lit (reduce combine-seq-nodes acts)])
                    groups)
              any-bt? (some (fn [[_ act]] (opt-can-backtrack? act)) combined-groups)
              wrap-let (fn [body] (if bind-pair `(let ~bind-pair ~body) body))
              lit-facts (fn [lit]
                          (if (not= lit :clojure.core.match/not-found)
                            (update facts' :present conj ocr)
                            facts'))]
          (wrap-let
            (cond
              ;; No arm backtracks -> pure `case` or hoisted `cond`!
              (not any-bt?)
              (let [def-expr (emit-opt default facts' done-k tail?)]
                (if all-case-safe?
                  (let [arms (mapcat (fn [[lit act]]
                                       [lit (emit-opt act (lit-facts lit) done-k tail?)])
                                     combined-groups)]
                    `(case ~ocr
                       ~@arms
                       ~def-expr))
                  (let [arms (mapcat (fn [[lit act]]
                                       [(if (keyword? lit)
                                          `(clojure.core/identical? ~ocr ~lit)
                                          `(clojure.core/= ~ocr ~lit))
                                        (emit-opt act (lit-facts lit) done-k tail?)])
                                     combined-groups)]
                    `(cond ~@arms
                           :else ~def-expr))))

              ;; Default is FailNode -> arms inherit tail?/done-k; misses fall through
              (fail-node? default)
              (let [miss-expr (if (or tail? (nil? done-k))
                                `(throw (Exception. "No match found."))
                                nil)]
                (if all-case-safe?
                  (let [arms (mapcat (fn [[lit act]]
                                       [lit (emit-opt act (lit-facts lit) done-k tail?)])
                                     combined-groups)]
                    `(case ~ocr
                       ~@arms
                       ~miss-expr))
                  (let [arms (mapcat (fn [[lit act]]
                                       [(if (keyword? lit)
                                          `(clojure.core/identical? ~ocr ~lit)
                                          `(clojure.core/= ~ocr ~lit))
                                        (emit-opt act (lit-facts lit) done-k tail?)])
                                     combined-groups)]
                    `(cond ~@arms
                           :else ~miss-expr))))

              ;; Atomic default with no enclosing done-k -> splice into arms, zero call/1cc if arms don't backtrack!
              (and (atomic-leaf? default) (nil? done-k) tail?)
              (let [def-val (opt-leaf-expr default facts')]
                (if all-case-safe?
                  (let [arms (mapcat (fn [[lit act]]
                                       (let [spliced (combine-seq-nodes act default)]
                                         [lit (emit-opt spliced (lit-facts lit) nil true)]))
                                     combined-groups)]
                    `(case ~ocr
                       ~@arms
                       ~def-val))
                  (let [arms (mapcat (fn [[lit act]]
                                       (let [spliced (combine-seq-nodes act default)]
                                         [(if (keyword? lit)
                                            `(clojure.core/identical? ~ocr ~lit)
                                            `(clojure.core/= ~ocr ~lit))
                                          (emit-opt spliced (lit-facts lit) nil true)]))
                                     combined-groups)]
                    `(cond ~@arms
                           :else ~def-val))))

              ;; General backtracking literal chain: sunk call/1cc
              :else
              (emit-with-sunk-escape
                (fn [k]
                  (if all-case-safe?
                    (let [arms (mapcat (fn [[lit act]]
                                         [lit (emit-opt act (lit-facts lit) k false)])
                                       combined-groups)]
                      `(case ~ocr
                         ~@arms
                         nil))
                    (let [arms (mapcat (fn [[lit act]]
                                         [(if (keyword? lit)
                                            `(clojure.core/identical? ~ocr ~lit)
                                            `(clojure.core/= ~ocr ~lit))
                                          (emit-opt act (lit-facts lit) k false)])
                                       combined-groups)]
                      `(cond ~@arms))))
                default
                facts'
                done-k
                tail?)))))

      ;; Optimization 6: Elide redundant (subvec v 0 n) + length check on rest-vectors
      (when (and (= 1 (count (:cases node)))
                 (let [[pat act] (first (:cases node))]
                   (elidable-prefix-subvec? (:occurrence node) pat act facts)))
        (let [[pat act] (first (:cases node))
              orig (elidable-prefix-subvec? (:occurrence node) pat act facts)
              facts' (assoc-in facts [:subvec-alias (:occurrence node)] orig)
              combined (combine-seq-nodes act (:default node))]
          (emit-opt combined facts' done-k tail?)))

      ;; General single SwitchNode
      (let [{:keys [occurrence cases default]} node
            [ocr bind-pair facts'] (resolve-occurrence occurrence facts)
            wrap-let (fn [body] (if bind-pair `(let ~bind-pair ~body) body))
            ;; Splice only when `default` is an atomic leaf (zero code bloat!).
            backtracks? (cases-can-backtrack? cases)
            spliceable? (and backtracks?
                             (not (fail-node? default))
                             (= 1 (count cases))
                             (atomic-leaf? default)
                             (nil? done-k)
                             tail?)
            ;; Recognize `(not= ocr :clojure.core.match/not-found)` guard from MapKeyPattern
            not-found-check? (fn [test-expr]
                               (and (seq? test-expr)
                                    (= 'clojure.core/not= (first test-expr))
                                    (= :clojure.core.match/not-found (nth test-expr 2 nil))))]
        (wrap-let
          (cond
            ;; Spliced single-case backtracking switch: ZERO call/1cc!
            spliceable?
            (let [[pat act] (first cases)
                  test-expr (opt-pattern-test ocr pat facts')
                  act-facts (cond-> (enrich-facts-for-pattern facts' ocr pat)
                              (not-found-check? test-expr) (update :present conj ocr))
                  spliced   (combine-seq-nodes act default)]
              `(if ~test-expr
                 ~(emit-opt spliced act-facts done-k tail?)
                 ~(emit-opt default facts' done-k tail?)))

            ;; Non-backtracking SwitchNode
            (not backtracks?)
            (let [clauses (mapcat (fn [[pat act]]
                                    (let [test-expr (opt-pattern-test ocr pat facts')
                                          act-facts (cond-> (enrich-facts-for-pattern facts' ocr pat)
                                                      (not-found-check? test-expr) (update :present conj ocr))]
                                      [test-expr (emit-opt act act-facts done-k tail?)]))
                                  cases)]
              `(cond ~@clauses
                     :else ~(emit-opt default facts' done-k tail?)))

            ;; Default is FailNode: misses fall through to enclosing default
            (fail-node? default)
            (let [clauses (mapcat (fn [[pat act]]
                                    (let [test-expr (opt-pattern-test ocr pat facts')
                                          act-facts (cond-> (enrich-facts-for-pattern facts' ocr pat)
                                                      (not-found-check? test-expr) (update :present conj ocr))]
                                      [test-expr (emit-opt act act-facts done-k tail?)]))
                                  cases)]
              (if (or tail? (nil? done-k))
                `(cond ~@clauses
                       :else (throw (Exception. "No match found.")))
                `(cond ~@clauses)))

            ;; Atomic default & outer non-backtracking guard (e.g. ILookup/map?):
            ;; sink call/1cc INSIDE the true branch so non-matching values skip call/1cc!
            (and (= 1 (count cases)) (atomic-leaf? default) (nil? done-k) tail?)
            (let [[pat act] (first cases)
                  test-expr (opt-pattern-test ocr pat facts')
                  act-facts (cond-> (enrich-facts-for-pattern facts' ocr pat)
                              (not-found-check? test-expr) (update :present conj ocr))
                  def-val   (opt-leaf-expr default facts')]
              `(if ~test-expr
                 ~(emit-with-sunk-escape
                    (fn [k] (emit-opt act act-facts k false))
                    default
                    facts'
                    nil
                    true)
                 ~def-val))

            ;; General backtracking SwitchNode: sunk call/1cc
            :else
            (emit-with-sunk-escape
              (fn [k]
                (let [clauses (mapcat (fn [[pat act]]
                                        (let [test-expr (opt-pattern-test ocr pat facts')
                                              act-facts (cond-> (enrich-facts-for-pattern facts' ocr pat)
                                                          (not-found-check? test-expr) (update :present conj ocr))]
                                          [test-expr (emit-opt act act-facts k false)]))
                                      cases)]
                  `(cond ~@clauses)))
              default
              facts'
              done-k
              tail?)))))

    :else
    (throw (ex-info "Unknown core.match DAG node" {:node node}))))

(def ^:private empty-facts
  {:ilookup #{}
   :vectors #{}
   :vec-min-len {}
   :present #{}
   :cse {}
   :subvec-alias {}})

;; -----------------------------------------------------------------------------
;; Top-level compiler entry point & public macros

(defn executable-form
  "Compile a core.match DAG node to Clojure/Jolt code using the active *strategy*."
  [node]
  (if m/*recur-present*
    ;; Preserve tail-position recur semantics exactly as clojure.core.match does.
    (mp/n-to-clj node)
    (case *strategy*
      :chez-opt            (emit-opt node empty-facts nil true)
      :chez-single-escape  (emit-single-escape-root node `call-1cc)
      :letcc-single-escape (emit-single-escape-root node `cont/call-cc)
      :chez-per-switch     (emit-per-switch node `call-1cc nil)
      :letcc-per-switch    (emit-per-switch node `cont/call-cc nil)
      (throw (ex-info (str "Unknown jolt.core.match/*strategy*: " *strategy*)
                      {:strategy *strategy*})))))

(defn clj-form [vars clauses]
  (when @m/*syntax-check* (m/check-matrix-args vars clauses))
  (let [actions (map second (partition 2 clauses))
        recur-present? (m/recur-present? actions)]
    (assert (not (and m/*no-backtrack* recur-present?))
      "Recur form present yet *no-backtrack* set to true")
    (binding [m/*recur-present* (or m/*recur-present*
                                    recur-present?
                                    m/*no-backtrack*)]
      (-> (m/emit-matrix vars clauses)
          m/compile
          executable-form))))

(defmacro match
  "Drop-in replacement for clojure.core.match/match using Chez continuations."
  [vars & clauses]
  (let [[vars clauses]
        (if (vector? vars)
          [vars clauses]
          [(vector vars)
           (mapcat (fn [[c a]]
                     [(if (not= c :else) (vector c) c) a])
                   (partition 2 clauses))])]
    (binding [m/*line*   (-> &form meta :line)
              m/*locals* (dissoc &env '_)
              m/*warned* (atom false)]
      `~(clj-form vars clauses))))

(defmacro matchv
  "Drop-in replacement for clojure.core.match/matchv using Chez continuations."
  [type vars & clauses]
  (binding [m/*vector-type* type
            m/*line*        (-> &form meta :line)
            m/*locals*      (dissoc &env '_)
            m/*warned*      (atom false)]
    `~(clj-form vars clauses)))

(defmacro matchm
  "Drop-in replacement for clojure.core.match/matchm using Chez continuations."
  [vars & clauses]
  (let [[vars clauses]
        (if (vector? vars)
          [vars clauses]
          [(vector vars)
           (mapcat (fn [[c a]]
                     [(if (not= c :else) (vector c) c) a])
                   (partition 2 clauses))])]
    (binding [m/*match-lookup* true
              m/*line*         (-> &form meta :line)
              m/*locals*       (dissoc &env '_)
              m/*warned*       (atom false)]
      `~(clj-form vars clauses))))

(defmacro match-let
  "Drop-in replacement for clojure.core.match/match-let using Chez continuations."
  [bindings & body]
  (let [bindvars# (take-nth 2 bindings)]
    `(let ~bindings
       (match [~@bindvars#]
         ~@body))))
