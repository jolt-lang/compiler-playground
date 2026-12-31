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

(defn- ref-key [k]
  (cond
    (symbol? k) (name k)
    (keyword? k) (if-let [ns-part (namespace k)]
                   (str ns-part "/" (name k))
                   (name k))
    (string? k) k
    :else (str k)))

(defn register-schema!
  "Registers `schema` under `sym` in the katamari.types registry and returns it."
  [sym schema]
  (let [k (ref-key sym)]
    (swap! registry assoc k schema sym schema)
    schema))

(defn resolve-ref
  "Looks up a registered schema by symbol, keyword, or string name."
  [sym]
  (let [reg @registry
        k (ref-key sym)]
    (cond
      (contains? reg sym) (get reg sym)
      (contains? reg k) (get reg k)
      :else nil)))

(defn- mismatch [path expected actual reason]
  {:path path
   :expected expected
   :actual actual
   :reason reason})

(defn- parse-int-opts [opts]
  (if (map? opts) opts {}))

(declare explain-mismatch)

(defn- explain-map-entries [schema entries closed? x path visiting]
  (if-not (map? x)
    (mismatch path schema x "expected map")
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
                (if-let [err (explain-mismatch sub-schema (get x k) (conj path k) visiting)]
                  err
                  (recur (next es)))
                (if optional?
                  (recur (next es))
                  (mismatch (conj path k) sub-schema nil
                            (str "missing required key " (pr-str k))))))))))))

(defn- explain-seq-items [schema elem-schema x path visiting]
  (loop [i 0
         xs (seq x)]
    (when xs
      (if-let [err (explain-mismatch elem-schema (first xs) (conj path i) visiting)]
        err
        (recur (inc i) (next xs))))))

(defn- explain-vector-schema [schema items x path visiting]
  (if-not (vector? x)
    (mismatch path schema x "expected vector")
    (let [has-opts (and (= (count items) 3) (map? (nth items 1)))
          opts (if has-opts (nth items 1) {})
          elem-schema (if has-opts (nth items 2) (nth items 1))
          min-len (:min opts)
          max-len (:max opts)
          len (count x)]
      (cond
        (and (number? min-len) (< len min-len))
        (mismatch path schema x (str "vector length " len " is below minimum " min-len))

        (and (number? max-len) (> len max-len))
        (mismatch path schema x (str "vector length " len " exceeds maximum " max-len))

        :else
        (explain-seq-items schema elem-schema x path visiting)))))

(defn- explain-vector-form [schema x path visiting]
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
        (explain-map-entries schema entries closed? x path visiting))

      :vector
      (explain-vector-schema schema schema x path visiting)

      :set
      (if-not (set? x)
        (mismatch path schema x "expected set")
        (let [elem-schema (nth schema 1)]
          (loop [xs (seq x)]
            (when xs
              (if-let [err (explain-mismatch elem-schema (first xs) path visiting)]
                err
                (recur (next xs)))))))

      :sequential
      (if-not (sequential? x)
        (mismatch path schema x "expected sequential collection")
        (explain-seq-items schema (nth schema 1) x path visiting))

      :maybe
      (when-not (nil? x)
        (explain-mismatch (nth schema 1) x path visiting))

      :or
      (let [branches (rest schema)]
        (loop [bs (seq branches)]
          (if bs
            (if (nil? (explain-mismatch (first bs) x path visiting))
              nil
              (recur (next bs)))
            (mismatch path schema x "value did not match any :or branch"))))

      :enum
      (let [lits (rest schema)]
        (if (some #(= % x) lits)
          nil
          (mismatch path schema x "value is outside :enum")))

      :=
      (let [expected (nth schema 1)]
        (if (= x expected)
          nil
          (mismatch path schema x (str "expected value equal to " (pr-str expected)))))

      :ref
      (let [target-name (nth schema 1)
            rk (ref-key target-name)]
        (if (contains? visiting rk)
          nil
          (if-let [resolved (resolve-ref target-name)]
            (explain-mismatch resolved x path (conj visiting rk))
            (mismatch path schema x (str "unknown schema ref " (pr-str target-name))))))

      :->
      (if (fn? x)
        nil
        (mismatch path schema x "expected function"))

      (mismatch path schema x (str "unsupported schema constructor " (pr-str head))))))

(defn- explain-map-schema [schema x path visiting]
  (cond
    (contains? schema :schema)
    (explain-mismatch (:schema schema) x path visiting)

    (contains? schema :pred)
    (let [pred (:pred schema)]
      (if (and (fn? pred) (pred x))
        nil
        (mismatch path schema x "value failed custom predicate")))

    :else
    (if-not (map? x)
      (mismatch path schema x "expected map")
      (loop [es (seq schema)]
        (when es
          (let [[k sub-schema] (first es)]
            (if (contains? x k)
              (if-let [err (explain-mismatch sub-schema (get x k) (conj path k) visiting)]
                err
                (recur (next es)))
              (mismatch (conj path k) sub-schema nil
                        (str "missing required key " (pr-str k))))))))))

(defn explain-mismatch
  "Returns nil if `x` satisfies `schema`, or a mismatch map {:path :expected :actual :reason}."
  ([schema x] (explain-mismatch schema x [] #{}))
  ([schema x path visiting]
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
     (let [rk (ref-key schema)]
       (if (contains? visiting rk)
         nil
         (if-let [resolved (resolve-ref schema)]
           (explain-mismatch resolved x path (conj visiting rk))
           (mismatch path schema x (str "unknown schema symbol " (pr-str schema))))))

     (vector? schema)
     (if (empty? schema)
       (mismatch path schema x "empty schema vector")
       (explain-vector-form schema x path visiting))

     (map? schema)
     (explain-map-schema schema x path visiting)

     (fn? schema)
     (if (schema x)
       nil
       (mismatch path schema x "value failed predicate"))

     :else
     (mismatch path schema x (str "unsupported schema " (pr-str schema))))))

(defn valid?
  "Returns true if `x` satisfies `schema`, false otherwise."
  [schema x]
  (nil? (explain-mismatch schema x [] #{})))

(defn validate!
  "Validates `x` against `schema` at runtime (always active, including release builds).
   Returns `x` when valid; throws ex-info with concrete :path and :reason otherwise."
  [schema x]
  (if-let [err (explain-mismatch schema x [] #{})]
    (throw (ex-info (str "Validation failed at " (pr-str (:path err)) ": " (:reason err))
                    (assoc err :katamari.types/error :validation-failed)))
    x))

(defn check
  "Static compile-time schema check. Acts as identity at runtime."
  [_schema x]
  x)

(defn hole-runtime
  "Runtime stub for unresolved typed holes."
  [tag]
  (throw (ex-info (str "Unresolved typed hole: " (pr-str tag))
                  {:katamari.types/hole tag})))

(defn- value-type-label [x]
  (cond
    (nil? x) :nil
    (boolean? x) :boolean
    (int? x) :int
    (number? x) :number
    (string? x) :string
    (keyword? x) :keyword
    (symbol? x) :symbol
    (vector? x) :vector
    (map? x) :map
    (set? x) :set
    (sequential? x) :sequential
    (fn? x) :fn
    :else :any))

(defn explain
  "Returns a structured runtime explanation map for `x`."
  [x]
  {:value x
   :type (value-type-label x)
   :meta (meta x)
   :version version})

(defmacro hole
  "Typed hole placeholder. Fails compilation with expected type and suggestions."
  [tag]
  (list 'katamari.types/hole-runtime tag))

(defmacro def
  "Defines a named schema and registers it in katamari.types/registry."
  [sym schema]
  (list 'do
        (list 'katamari.types/register-schema! (list 'quote sym) schema)
        (list 'def sym schema)))
