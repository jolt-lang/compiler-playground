;; Compiler-owned katamari.types runtime library (schema spec 0.1.0).
;; Runtime validation (`validate!`) always executes even when assertions are elided.
;; `check` is a runtime identity checked statically by the compiler.
;; `hole` throws at runtime if reached and is reported statically with suggestions.
;; The `def` macro lives at the bottom of the file so it never shadows the
;; special form inside this namespace.

(ns katamari.types
  (:refer-clojure :exclude [def]))

(def version "0.1.0")

(def registry (atom {}))

(defn- key-name [k]
  (cond
    (string? k) k
    (keyword? k) (if-let [ns-part (namespace k)]
                   (str ns-part "/" (name k))
                   (name k))
    (symbol? k) (if-let [ns-part (namespace k)]
                  (str ns-part "/" (name k))
                  (name k))
    :else (str k)))

(defn register!
  "Registers `schema` under `sym` in the katamari.types registry and returns it."
  [sym schema]
  (let [k (key-name sym)]
    (swap! registry assoc k schema)
    schema))

(defn register-schema!
  "Alias for `register!` shared across Blood Jolt and light-cljs."
  [sym schema]
  (register! sym schema))

(defn lookup
  "Looks up a registered schema by symbol, keyword, or string name."
  [sym]
  (get @registry (key-name sym)))

(defn resolve-ref
  "Alias for `lookup` shared across Blood Jolt and light-cljs."
  [sym]
  (lookup sym))

(defn snapshot-registry
  "Returns an immutable snapshot of the current katamari.types registry map."
  []
  @registry)

(defn- mismatch [path schema value reason]
  {:katamari.types/error :validation-failed
   :path path
   :schema schema
   :value value
   :reason reason})

(defn- parse-int-opts [opts]
  (if (map? opts) opts {}))

(declare explain-mismatch-in mutable-array-seq?)

(defn- count-own-proto-markers [obj]
  (let [obj-to-str (.-toString (.-prototype js/Object))
        ks (js/Object.getOwnPropertyNames obj)
        n (.-length ks)]
    (loop [i 0
           c 0]
      (if (< i n)
        (let [desc (js/Object.getOwnPropertyDescriptor obj (aget ks i))
              v (when desc (.-value desc))
              hit (and (some? v)
                       (identical? "[object Symbol]" (.call obj-to-str v))
                       (let [kf (js/Symbol.keyFor v)]
                         (and (some? kf)
                              (identical? "[object String]" (.call obj-to-str kf))
                              (identical? 0 (.indexOf kf "light-cljs.protocol")))))]
          (recur (inc i) (if hit (inc c) c)))
        c))))

(defn- has-proto-marker? [x]
  (loop [obj x]
    (cond
      (nil? obj) false
      (not (identical? 0 (count-own-proto-markers obj))) true
      :else (recur (js/Object.getPrototypeOf obj)))))

(defn- builtin-map? [x]
  (and (some? x)
       (or (instance? PersistentArrayMap x)
           (instance? PersistentHashMap x)
           (instance? ObjMap x))
       (not (has-proto-marker? x))))

(defn- explain-map-entries [reg schema entries closed? x path]
  (cond
    (not (map? x))
    (mismatch path schema x "expected map")

    (and (or closed? (seq entries)) (not (builtin-map? x)))
    (mismatch path schema x "custom map implementation not supported for keyed or closed :map schema")

    :else
    (let [declared (reduce (fn [acc entry]
                             (if (and (vector? entry) (pos? (count entry)))
                               (conj acc (nth entry 0))
                               acc))
                           #{}
                           entries)
          extra-err (when closed?
                      (loop [ks (seq (keys x))]
                        (when ks
                          (let [k (first ks)]
                            (if (contains? declared k)
                              (recur (next ks))
                              (mismatch (conj path k) schema (get x k)
                                        (str "unexpected key " (pr-str k) " in closed map")))))))]
      (if extra-err
        extra-err
        (loop [es (seq entries)]
          (when es
            (let [entry (first es)
                  k (nth entry 0)
                  has-opts (and (= (count entry) 3) (map? (nth entry 1)))
                  opts (if has-opts (nth entry 1) {})
                  sub-schema (if has-opts (nth entry 2) (nth entry 1))
                  optional? (true? (:optional opts))]
              (if (contains? x k)
                (let [v2 (get x k)
                      v3 (get x k ::not-found)]
                  (if-let [err (or (explain-mismatch-in reg sub-schema v2 (conj path k) #{})
                                   (when-not (identical? v3 v2)
                                     (explain-mismatch-in reg sub-schema v3 (conj path k) #{})))]
                    err
                    (recur (next es))))
                (if optional?
                  (let [v2 (get x k)
                        v3 (get x k ::not-found)]
                    (if-let [err (or (when (some? v2)
                                       (explain-mismatch-in reg sub-schema v2 (conj path k) #{}))
                                     (when (and (not (identical? v3 ::not-found))
                                                (not (identical? v3 v2)))
                                       (explain-mismatch-in reg sub-schema v3 (conj path k) #{})))]
                      err
                      (recur (next es))))
                  (mismatch (conj path k) sub-schema nil
                            (str "missing required key " (pr-str k))))))))))))

(defn- explain-seq-items [reg schema eschema x path check-spine?]
  (let [indexed? (satisfies? IIndexed x)
        first-err (when (satisfies? ISeq x)
                    (let [xs0 (seq x)]
                      (cond
                        (and check-spine? xs0 (or (mutable-array-seq? xs0) (has-proto-marker? xs0)))
                        (mismatch path schema x "custom sequential implementation not supported for constrained :sequential schema")
                        :else
                        (let [fv (first x)]
                          (when (or xs0 (some? fv))
                            (when-not (and xs0 (identical? fv (first xs0)))
                              (explain-mismatch-in reg eschema fv (conj path 0) #{})))))))]
    (or first-err
        (loop [i 0
               xs (seq x)]
          (when xs
            (if (and check-spine? (or (mutable-array-seq? xs) (has-proto-marker? xs)))
              (mismatch path schema x "custom sequential implementation not supported for constrained :sequential schema")
              (let [elem (first xs)]
                (if-let [err (explain-mismatch-in reg eschema elem (conj path i) #{})]
                  err
                  (if indexed?
                    (let [nth-v (nth x i)]
                      (if (identical? nth-v elem)
                        (recur (inc i) (next xs))
                        (if-let [err (explain-mismatch-in reg eschema nth-v (conj path i) #{})]
                          err
                          (recur (inc i) (next xs)))))
                    (recur (inc i) (next xs)))))))))))

(defn- builtin-vector? [x]
  (and (some? x)
       (or (instance? PersistentVector x)
           (instance? Subvec x)
           (instance? MapEntry x))
       (identical? 0 (count-own-proto-markers x))
       (let [proto (js/Object.getPrototypeOf x)]
         (and (some? proto)
              (let [pc (count-own-proto-markers proto)]
                (or (identical? pc 0) (identical? pc 1)))
              (not (has-proto-marker? (js/Object.getPrototypeOf proto)))))))

(defn- mutable-array-seq? [x]
  (let [ks (js/Object.getOwnPropertyNames x)
        n (.-length ks)]
    (or (loop [i 0
               has-arr false
               has-true false
               has-indexed false]
          (if (< i n)
            (let [desc (js/Object.getOwnPropertyDescriptor x (aget ks i))
                  v (when desc (.-value desc))]
              (recur (inc i)
                     (or has-arr (and (some? v) (or (js/Array.isArray v) (js/ArrayBuffer.isView v))))
                     (or has-true (identical? v true))
                     (or has-indexed (identical? v "indexed"))))
            (and has-arr has-true has-indexed)))
        (and (satisfies? IChunkedSeq x)
             (not (loop [i 0]
                    (if (< i n)
                      (let [desc (js/Object.getOwnPropertyDescriptor x (aget ks i))
                            v (when desc (.-value desc))]
                        (if (instance? PersistentVector v)
                          true
                          (recur (inc i))))
                      false)))
             (let [cf (chunk-first x)]
               (when (some? cf)
                 (let [cks (js/Object.getOwnPropertyNames cf)
                       cn (.-length cks)]
                   (loop [i 0]
                     (if (< i cn)
                       (let [desc (js/Object.getOwnPropertyDescriptor cf (aget cks i))
                             v (when desc (.-value desc))]
                         (if (and (some? v) (or (js/Array.isArray v) (js/ArrayBuffer.isView v)))
                           true
                           (recur (inc i))))
                       false)))))))))

(defn- builtin-sequential? [x]
  (and (some? x)
       (sequential? x)
       (not (mutable-array-seq? x))
       (or (builtin-vector? x)
           (not (has-proto-marker? x)))))

(defn- builtin-set? [x]
  (and (some? x)
       (instance? PersistentHashSet x)
       (not (has-proto-marker? x))))

(defn- explain-vector-schema [reg schema items x path]
  (if-not (vector? x)
    (mismatch path schema x "expected vector")
    (let [has-opts (and (= (count items) 3) (map? (nth items 1)))
          opts (if has-opts (nth items 1) {})
          elem-schema (if has-opts (nth items 2) (nth items 1))
          min-len (:min opts)
          max-len (:max opts)
          len (count x)]
      (cond
        (not (and (int? len) (>= len 0)))
        (mismatch path schema x "vector count must be a non-negative integer")

        (and (number? min-len) (< len min-len))
        (mismatch path schema x (str "vector length " len " is below minimum " min-len))

        (and (number? max-len) (> len max-len))
        (mismatch path schema x (str "vector length " len " exceeds maximum " max-len))

        (and (not (builtin-vector? x))
             (or (and (number? min-len) (pos? min-len))
                 (some? max-len)
                 (not (or (= elem-schema :any) (= elem-schema :infer) (= elem-schema 'any?)))))
        (mismatch path schema x "custom vector implementation not supported for constrained :vector schema")

        :else
        (let [indexed? (satisfies? IIndexed x)]
          (loop [i 0
                 xs (seq x)]
            (if xs
              (let [elem (first xs)]
                (if-let [err (explain-mismatch-in reg elem-schema elem (conj path i) #{})]
                  err
                  (if indexed?
                    (let [nth-v (nth x i)]
                      (if (identical? nth-v elem)
                        (recur (inc i) (next xs))
                        (if-let [err (explain-mismatch-in reg elem-schema nth-v (conj path i) #{})]
                          err
                          (recur (inc i) (next xs)))))
                    (recur (inc i) (next xs)))))
              (when (not= i len)
                (mismatch path schema x (str "vector seq length " i " does not match count " len))))))))))

(defn- strict-scalar-eq? [expected x]
  (cond
    (nil? expected) (nil? x)
    (boolean? expected) (and (boolean? x) (= expected x))
    (string? expected) (and (string? x) (= expected x))
    (keyword? expected) (and (keyword? x) (= expected x))
    (symbol? expected) (and (symbol? x) (= expected x))
    (int? expected) (and (int? x) (= expected x))
    :else (= expected x)))

(defn- explain-vector-form [reg schema x path expanding]
  (let [head (first schema)]
    (case head
      :int
      (if-not (int? x)
        (mismatch path schema x "expected int")
        (let [opts (if (= (count schema) 2) (parse-int-opts (nth schema 1)) {})
              min-v (:min opts)
              max-v (:max opts)]
          (cond
            (and (number? min-v) (< x min-v))
            (mismatch path schema x (str "integer " x " is below minimum " min-v))
            (and (number? max-v) (> x max-v))
            (mismatch path schema x (str "integer " x " exceeds maximum " max-v))
            :else nil)))

      :map
      (let [tail (rest schema)
            has-opts (and (seq tail) (map? (first tail)))
            opts (if has-opts (first tail) {})
            entries (if has-opts (rest tail) tail)
            closed? (true? (:closed opts))]
        (explain-map-entries reg schema entries closed? x path))

      :vector
      (explain-vector-schema reg schema schema x path)

      :set
      (if-not (set? x)
        (mismatch path schema x "expected set")
        (let [elem-schema (nth schema 1)]
          (if (and (not (builtin-set? x))
                   (not (or (= elem-schema :any) (= elem-schema :infer) (= elem-schema 'any?))))
            (mismatch path schema x "custom set implementation not supported for constrained :set schema")
            (loop [xs (seq x) i 0]
              (when xs
                (if-let [err (explain-mismatch-in reg elem-schema (first xs) (conj path i) #{})]
                  err
                  (recur (next xs) (inc i))))))))

      :sequential
      (let [eschema (nth schema 1)
            constrained? (not (or (= eschema :any) (= eschema :infer) (= eschema 'any?)))]
        (cond
          (not (sequential? x))
          (mismatch path schema x "expected sequential collection")

          (and constrained? (not (builtin-sequential? x)))
          (mismatch path schema x "custom sequential implementation not supported for constrained :sequential schema")

          :else
          (explain-seq-items reg schema eschema x path constrained?)))

      :maybe
      (when-not (nil? x)
        (explain-mismatch-in reg (nth schema 1) x path expanding))

      :or
      (let [branches (rest schema)]
        (loop [bs (seq branches)]
          (if bs
            (if (nil? (explain-mismatch-in reg (first bs) x path expanding))
              nil
              (recur (next bs)))
            (mismatch path schema x "value did not match any :or branch"))))

      :enum
      (let [lits (rest schema)]
        (if (some #(strict-scalar-eq? % x) lits)
          nil
          (mismatch path schema x "value is outside :enum")))

      :=
      (let [expected (nth schema 1)]
        (if (strict-scalar-eq? expected x)
          nil
          (mismatch path schema x (str "expected value equal to " (pr-str expected)))))

      :ref
      (let [target-name (nth schema 1)
            rk (key-name target-name)]
        (if (contains? expanding rk)
          (mismatch path schema x (str "unproductive recursive schema ref: " rk))
          (if-let [resolved (get reg rk)]
            (explain-mismatch-in reg resolved x path (conj expanding rk))
            (mismatch path schema x (str "unknown schema ref: " rk)))))

      :->
      (if (ifn? x)
        nil
        (mismatch path schema x "expected function"))

      (mismatch path schema x (str "unsupported schema constructor " (pr-str head))))))

(defn- explain-map-schema [reg schema x path expanding]
  (cond
    (contains? schema :schema)
    (explain-mismatch-in reg (:schema schema) x path expanding)

    (contains? schema :pred)
    (let [pred (:pred schema)]
      (if (and (ifn? pred) (pred x))
        nil
        (mismatch path schema x "value failed custom predicate")))

    :else
    (if-not (map? x)
      (mismatch path schema x "expected map")
      (loop [es (seq schema)]
        (when es
          (let [[k sub-schema] (first es)]
            (if (contains? x k)
              (let [v2 (get x k)
                    v3 (get x k ::not-found)]
                (if-let [err (or (explain-mismatch-in reg sub-schema v2 (conj path k) #{})
                                 (when-not (identical? v3 v2)
                                   (explain-mismatch-in reg sub-schema v3 (conj path k) #{})))]
                  err
                  (recur (next es))))
              (mismatch (conj path k) sub-schema nil
                        (str "missing required key " (pr-str k))))))))))

(defn- explain-mismatch-in [reg schema x path expanding]
  (cond
    (keyword? schema)
    (case schema
      (:any :infer) nil
      :nil (when-not (nil? x) (mismatch path :nil x "expected nil"))
      :boolean (when-not (boolean? x) (mismatch path :boolean x "expected boolean"))
      :int (when-not (int? x) (mismatch path :int x "expected int"))
      :number (when-not (number? x) (mismatch path :number x "expected number"))
      :string (when-not (string? x) (mismatch path :string x "expected string"))
      :keyword (when-not (keyword? x) (mismatch path :keyword x "expected keyword"))
      :symbol (when-not (symbol? x) (mismatch path :symbol x "expected symbol"))
      (mismatch path schema x (str "unknown schema keyword " (pr-str schema))))

    (symbol? schema)
    (case schema
      any? nil
      nil? (when-not (nil? x) (mismatch path schema x "expected nil"))
      boolean? (when-not (boolean? x) (mismatch path schema x "expected boolean"))
      int? (when-not (int? x) (mismatch path schema x "expected int"))
      number? (when-not (number? x) (mismatch path schema x "expected number"))
      string? (when-not (string? x) (mismatch path schema x "expected string"))
      keyword? (when-not (keyword? x) (mismatch path schema x "expected keyword"))
      symbol? (when-not (symbol? x) (mismatch path schema x "expected symbol"))
      (let [rk (key-name schema)]
        (if (contains? expanding rk)
          (mismatch path schema x (str "unproductive recursive schema ref: " rk))
          (if-let [resolved (get reg rk)]
            (explain-mismatch-in reg resolved x path (conj expanding rk))
            (mismatch path schema x (str "unknown schema ref: " rk))))))

    (vector? schema)
    (if (empty? schema)
      (mismatch path schema x "empty schema vector")
      (explain-vector-form reg schema x path expanding))

    (map? schema)
    (explain-map-schema reg schema x path expanding)

    (fn? schema)
    (if (schema x)
      nil
      (mismatch path schema x "value failed predicate"))

    :else
    (mismatch path schema x (str "unsupported schema " (pr-str schema)))))

(defn explain-mismatch
  "Returns nil if `x` satisfies `schema`, or a mismatch map {:katamari.types/error :path :schema :value :reason}."
  ([schema x] (explain-mismatch-in @registry schema x [] #{}))
  ([schema x path expanding] (explain-mismatch-in @registry schema x path expanding)))

(defn valid?
  "Returns true if `x` satisfies `schema`, false otherwise."
  [schema x]
  (nil? (explain-mismatch-in @registry schema x [] #{})))

(defn validate!
  "Validates `x` against `schema` at runtime (always active, including release builds).
   Returns `x` when valid; throws ex-info with concrete :path, :schema, :value, and :reason otherwise."
  [schema x]
  (if-let [err (explain-mismatch-in @registry schema x [] #{})]
    (throw (ex-info (str "katamari.types validation failed at " (:path err) ": " (:reason err)) err))
    x))

(defn validate-with-registry!
  "Validates `x` against `schema` using an explicit frozen registry snapshot."
  [reg schema x]
  (if-let [err (explain-mismatch-in reg schema x [] #{})]
    (throw (ex-info (str "katamari.types validation failed at " (:path err) ": " (:reason err)) err))
    x))

(defn check
  "Static compile-time schema check. Acts as identity at runtime."
  [_schema x]
  x)

(defn hole-runtime
  "Runtime stub for unresolved typed holes."
  [tag]
  (throw (ex-info (str "Unresolved katamari.types/hole: " tag)
                  {:katamari/hole tag})))

(defn- runtime-type-label [x]
  (cond
    (nil? x) "nil"
    (boolean? x) "boolean"
    (int? x) "int"
    (number? x) "number"
    (string? x) "string"
    (keyword? x) "keyword"
    (symbol? x) "symbol"
    (vector? x) "vector"
    (map? x) "map"
    (set? x) "set"
    (fn? x) "fn"
    :else (str (type x))))

(defn explain
  "Return a three-part Katamari explanation string for `x`."
  [x]
  (str "explain " (pr-str x) "\n"
       "Values:\n"
       "  type: " (runtime-type-label x) "\n"
       "Ownership/Escape:\n"
       "  storage: shared/escaping\n"
       "Representation:\n"
       "  op: dynamic\n"
       "  remaining checks: runtime"))

(defmacro hole
  "Typed hole placeholder. Fails compilation with expected type and suggestions."
  [tag]
  (list 'katamari.types/hole-runtime tag))

(defmacro def
  "Defines a named schema and registers it in katamari.types/registry, evaluating `schema` strictly once."
  [sym schema]
  (list 'do
        (list 'def sym schema)
        (list 'katamari.types/register! (list 'quote sym) sym)
        sym))
