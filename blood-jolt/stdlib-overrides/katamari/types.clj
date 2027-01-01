(ns katamari.types
  "Versioned runtime and compile-time contract namespace for Katamari (v0.1.0).
   Provides schema registration (`def`), runtime checking (`valid?`, `validate!`),
   static obligations (`check`), typed holes (`hole`), and explanations (`explain`)."
  (:refer-clojure :exclude [def]))

(def version "0.1.0")

(def ^:private registry* (atom {}))
(defonce schema-epoch (atom 0))

(defn- key-name [k]
  (cond
    (string? k) k
    (keyword? k) (if-let [ns-s (namespace k)] (str ns-s "/" (name k)) (name k))
    (symbol? k) (if-let [ns-s (namespace k)] (str ns-s "/" (name k)) (name k))
    :else (str k)))

(defn- builtin-sequential? [x]
  (or (instance? clojure.lang.PersistentVector x)
      (instance? clojure.lang.MapEntry x)
      (instance? clojure.lang.PersistentList x)
      (instance? clojure.lang.PersistentList$EmptyList x)
      (instance? clojure.lang.Cons x)
      (instance? clojure.lang.LazySeq x)
      (instance? clojure.lang.LongRange x)
      (instance? clojure.lang.PersistentVector$ChunkedSeq x)
      (instance? clojure.lang.PersistentQueue x)))

(defn register!
  "Register a named schema in the runtime registry."
  [name schema]
  (swap! registry* assoc (key-name name) schema)
  (swap! schema-epoch inc)
  schema)

(defn register-schema!
  "Alias for `register!` shared across Blood Jolt and light-cljs."
  [name schema]
  (register! name schema))

(defn lookup
  "Look up a registered schema by symbol, keyword, or string name."
  [name]
  (get @registry* (key-name name)))

(defn resolve-ref
  "Alias for `lookup` shared across Blood Jolt and light-cljs."
  [name]
  (lookup name))

(defn snapshot-registry
  "Return an immutable snapshot of the current schema registry map."
  []
  @registry*)

(defmacro def
  "Register `schema` in the katamari.types registry and bind `name` to it,
   evaluating `schema` strictly once."
  [name schema]
  (list 'do
        (list 'def name schema)
        (list 'katamari.types/register! (list 'quote name) name)
        name))

(defn- mk-err [path schema value reason]
  {:katamari.types/error :validation-failed
   :path path
   :schema schema
   :value value
   :reason reason})

(defn- builtin-map? [x]
  (or (instance? clojure.lang.PersistentArrayMap x)
      (instance? clojure.lang.PersistentHashMap x)))

(defn- builtin-vector? [x]
  (or (instance? clojure.lang.PersistentVector x)
      (instance? clojure.lang.MapEntry x)))

(defn- builtin-set? [x]
  (instance? clojure.lang.PersistentHashSet x))

(defn- strict-scalar-eq? [expected x]
  (cond
    (nil? expected) (nil? x)
    (boolean? expected) (and (boolean? x) (= expected x))
    (string? expected) (and (string? x) (= expected x))
    (keyword? expected) (and (keyword? x) (= expected x))
    (symbol? expected) (and (symbol? x) (= expected x))
    (integer? expected) (and (integer? x) (= expected x))
    :else (= expected x)))

(defn- first-error-in [reg schema x path expanding]
  (cond
    (or (= schema :any) (= schema :infer) (= schema 'any?))
    nil

    (or (= schema :nil) (= schema 'nil?))
    (when-not (nil? x)
      (mk-err path schema x "expected nil"))

    (or (= schema :boolean) (= schema 'boolean?))
    (when-not (boolean? x)
      (mk-err path schema x "expected boolean"))

    (or (= schema :int) (= schema 'int?))
    (when-not (integer? x)
      (mk-err path schema x "expected int"))

    (or (= schema :number) (= schema 'number?))
    (when-not (number? x)
      (mk-err path schema x "expected number"))

    (or (= schema :string) (= schema 'string?))
    (when-not (string? x)
      (mk-err path schema x "expected string"))

    (or (= schema :keyword) (= schema 'keyword?))
    (when-not (keyword? x)
      (mk-err path schema x "expected keyword"))

    (or (= schema :symbol) (= schema 'symbol?))
    (when-not (symbol? x)
      (mk-err path schema x "expected symbol"))

    (vector? schema)
    (let [head (first schema)]
      (case head
        :int
        (if-not (integer? x)
          (mk-err path schema x "expected int")
          (let [opts (when (map? (second schema)) (second schema))
                lo (:min opts)
                hi (:max opts)]
            (cond
              (and (some? lo) (< x lo))
              (mk-err path schema x (str "expected int >= " lo ", got " x))
              (and (some? hi) (> x hi))
              (mk-err path schema x (str "expected int <= " hi ", got " x))
              :else nil)))

        :map
        (if-not (map? x)
          (mk-err path schema x "expected map")
          (let [has-opts? (map? (second schema))
                opts (when has-opts? (second schema))
                closed? (boolean (:closed opts))
                entries (if has-opts? (subvec schema 2) (subvec schema 1))
                allowed (when closed? (set (map first entries)))]
            (if (and (or closed? (seq entries)) (not (builtin-map? x)))
              (mk-err path schema x "custom map implementation not supported for keyed or closed :map schema")
              (or
              (loop [i 0]
                (when (< i (count entries))
                  (let [entry (nth entries i)
                        k (nth entry 0)
                        fhas-opts? (and (= 3 (count entry)) (map? (nth entry 1)))
                        fopts (when fhas-opts? (nth entry 1))
                        opt? (boolean (:optional fopts))
                        fschema (if fhas-opts? (nth entry 2) (nth entry 1))]
                    (if (contains? x k)
                      (let [v2 (get x k)
                            v3 (get x k ::not-found)]
                        (if-let [e (or (first-error-in reg fschema v2 (conj path k) #{})
                                       (when-not (identical? v3 v2)
                                         (first-error-in reg fschema v3 (conj path k) #{})))]
                          e
                          (recur (inc i))))
                      (if opt?
                        (let [v2 (get x k)
                              v3 (get x k ::not-found)]
                          (if-let [e (or (when (some? v2)
                                           (first-error-in reg fschema v2 (conj path k) #{}))
                                         (when (and (not (identical? v3 ::not-found))
                                                    (not (identical? v3 v2)))
                                           (first-error-in reg fschema v3 (conj path k) #{})))]
                            e
                            (recur (inc i))))
                        (mk-err (conj path k) fschema nil (str "missing required key " k)))))))
              (when closed?
                (loop [ks (seq (keys x))]
                  (when ks
                    (let [k (first ks)]
                      (if (contains? allowed k)
                        (recur (next ks))
                        (mk-err (conj path k) schema (get x k) (str "disallowed key " k " in closed map")))))))))))

        :vector
        (if-not (vector? x)
          (mk-err path schema x "expected vector")
          (let [has-opts? (and (= 3 (count schema)) (map? (nth schema 1)))
                opts (when has-opts? (nth schema 1))
                eschema (if has-opts? (nth schema 2) (nth schema 1))
                lo (:min opts)
                hi (:max opts)
                n (count x)]
            (cond
              (and (not (builtin-vector? x))
                   (or (and (number? lo) (pos? lo))
                       (some? hi)
                       (not (or (= eschema :any) (= eschema :infer) (= eschema 'any?)))))
              (mk-err path schema x "custom vector implementation not supported for constrained :vector schema")
              (not (and (integer? n) (>= n 0)))
              (mk-err path schema x "vector count must be a non-negative integer")
              (and (some? lo) (< n lo))
              (mk-err path schema x (str "expected vector length >= " lo ", got " n))
              (and (some? hi) (> n hi))
              (mk-err path schema x (str "expected vector length <= " hi ", got " n))
              :else
              (let [iseq-err (when (instance? clojure.lang.ISeq x)
                               (let [xs0 (seq x)
                                     fv (first x)]
                                 (when (or xs0 (some? fv))
                                   (when-not (and xs0 (identical? fv (first xs0)))
                                     (first-error-in reg eschema fv (conj path 0) #{})))))]
                (or iseq-err
                    (loop [i 0
                           xs (seq x)]
                      (if xs
                        (let [elem (first xs)]
                          (if-let [e (first-error-in reg eschema elem (conj path i) #{})]
                            e
                            (let [nth-v (nth x i)]
                              (if (identical? nth-v elem)
                                (recur (inc i) (next xs))
                                (if-let [e (first-error-in reg eschema nth-v (conj path i) #{})]
                                  e
                                  (recur (inc i) (next xs)))))))
                        (when (not= i n)
                          (mk-err path schema x (str "vector seq length " i " does not match count " n))))))))))

        :set
        (if-not (set? x)
          (mk-err path schema x "expected set")
          (let [eschema (nth schema 1)]
            (if (and (not (builtin-set? x))
                     (not (or (= eschema :any) (= eschema :infer) (= eschema 'any?))))
              (mk-err path schema x "custom set implementation not supported for constrained :set schema")
              (loop [xs (seq x) i 0]
                (when xs
                  (if-let [e (first-error-in reg eschema (first xs) (conj path i) #{})]
                    e
                    (recur (next xs) (inc i))))))))

        :sequential
        (if-not (sequential? x)
          (mk-err path schema x "expected sequential")
          (let [eschema (nth schema 1)]
            (if (and (not (builtin-sequential? x))
                     (not (or (= eschema :any) (= eschema :infer) (= eschema 'any?))))
              (mk-err path schema x "custom sequential implementation not supported for constrained :sequential schema")
              (let [iseq-err (when (instance? clojure.lang.ISeq x)
                               (let [xs0 (seq x)
                                     fv (first x)]
                                 (when (or xs0 (some? fv))
                                   (when-not (and xs0 (identical? fv (first xs0)))
                                     (first-error-in reg eschema fv (conj path 0) #{})))))]
                (or iseq-err
                    (loop [xs (seq x) i 0]
                      (when xs
                        (if-let [e (first-error-in reg eschema (first xs) (conj path i) #{})]
                          e
                          (recur (next xs) (inc i))))))))))

        :maybe
        (when-not (nil? x)
          (first-error-in reg (nth schema 1) x path expanding))

        :or
        (let [branches (subvec schema 1)]
          (if (some #(nil? (first-error-in reg % x path expanding)) branches)
            nil
            (mk-err path schema x "value did not match any :or branch")))

        :enum
        (let [vals (subvec schema 1)]
          (if (some #(strict-scalar-eq? % x) vals)
            nil
            (mk-err path schema x (str "expected one of " (pr-str vals) ", got " (pr-str x)))))

        :=
        (let [want (nth schema 1)]
          (when-not (strict-scalar-eq? want x)
            (mk-err path schema x (str "expected " (pr-str want) ", got " (pr-str x)))))

        :ref
        (let [ref-name (key-name (nth schema 1))]
          (if (contains? expanding ref-name)
            (mk-err path schema x (str "unproductive recursive schema ref: " ref-name))
            (if-let [target (get reg ref-name)]
              (first-error-in reg target x path (conj expanding ref-name))
              (mk-err path schema x (str "unknown schema ref: " ref-name)))))

        :->
        (when-not (ifn? x)
          (mk-err path schema x "expected function"))

        (mk-err path schema x (str "unsupported schema constructor: " head))))

    (symbol? schema)
    (let [rn (key-name schema)]
      (if (contains? expanding rn)
        (mk-err path schema x (str "unproductive recursive schema ref: " rn))
        (if-let [target (get reg rn)]
          (first-error-in reg target x path (conj expanding rn))
          (mk-err path schema x (str "unknown schema ref: " rn)))))

    (fn? schema)
    (when-not (schema x)
      (mk-err path schema x "predicate returned false"))

    :else
    (mk-err path schema x (str "unsupported schema: " (pr-str schema)))))

(defn valid?
  "Returns true if `x` satisfies `schema`."
  [schema x]
  (nil? (first-error-in @registry* schema x [] #{})))

(defn validate!
  "Always-active boundary validation. Returns `x` if valid or throws ex-info
   with concrete `:path`, `:schema`, `:value`, and `:reason`."
  [schema x]
  (if-let [err (first-error-in @registry* schema x [] #{})]
    (throw (ex-info (str "katamari.types validation failed at " (:path err) ": " (:reason err)) err))
    x))

(defn validate-with-registry!
  "Always-active boundary validation against an explicit frozen registry snapshot."
  [reg schema x]
  (if-let [err (first-error-in reg schema x [] #{})]
    (throw (ex-info (str "katamari.types validation failed at " (:path err) ": " (:reason err)) err))
    x))

(defn check
  "Static compile-time schema assertion. Returns `x` unchanged at runtime."
  [_schema x]
  x)

(defmacro hole
  "Named typed hole. Rejected at compile time with expected type and suggestions;
   throws ex-info if ever reached at runtime."
  [tag]
  `(throw (ex-info (str "Unresolved katamari.types/hole: " ~tag)
                   {:katamari/hole ~tag})))

(defn- runtime-type-label [x]
  (cond
    (nil? x) "nil"
    (boolean? x) "boolean"
    (integer? x) "int"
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
  (if-let [rep (try (jolt.comp/katamari-explain x) (catch Throwable _ nil))]
    rep
    (str "explain " (pr-str x) "\n"
         "Values:\n"
         "  type: " (runtime-type-label x) "\n"
         "Ownership/Escape:\n"
         "  storage: shared/escaping\n"
         "Representation:\n"
         "  op: dynamic\n"
         "  remaining checks: runtime")))
