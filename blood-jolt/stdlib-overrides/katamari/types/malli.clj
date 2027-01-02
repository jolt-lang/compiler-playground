(ns katamari.types.malli
  "Optional Malli schema importer translating Malli declarations into reviewable
   `katamari.types` source strings while reporting unsupported predicates and
   decoders with exact schema paths."
  (:require [clojure.string :as str]))

(defn- push-path [base seg]
  (if (or (= base "") (= base "[]"))
    (str "[" seg "]")
    (let [inner (if (and (str/starts-with? base "[") (str/ends-with? base "]"))
                  (subs base 1 (dec (count base)))
                  base)]
      (str "[" inner " " seg "]"))))

(defn- transformer-sym? [s]
  (let [t (str s)]
    (or (str/starts-with? t "mt/")
        (str/includes? t "transformer")
        (= t "m/decoder")
        (= t "m/encoder"))))

(defn- format-opts [m allowed path findings]
  (let [opts (reduce-kv
               (fn [acc k v]
                 (cond
                   (contains? allowed k)
                   (conj acc (str (pr-str k) " " (pr-str v)))
                   (and (keyword? k)
                        (or (= (namespace k) "decode") (= (namespace k) "encode")))
                   (do
                     (swap! findings conj {:path (push-path path (pr-str k))
                                           :kind :unsupported-decoder
                                           :message (str "decoder/encoder property " k " is not part of katamari.types")})
                     acc)
                   :else
                   (do
                     (swap! findings conj {:path (push-path path (pr-str k))
                                           :kind :lossy-conversion
                                           :message (str "dropped unsupported option " k)})
                     acc)))
               []
               m)]
    (when (seq opts)
      (str "{" (str/join " " opts) "}"))))

(defn- translate-schema [schema path findings]
  (cond
    (keyword? schema)
    (case schema
      (:any :nil :boolean :int :number :string :keyword :symbol) (pr-str schema)
      :pos-int
      (do
        (swap! findings conj {:path path
                              :kind :lossy-conversion
                              :message "translated :pos-int to [:int {:min 1}]"})
        "[:int {:min 1}]")
      :re
      (do
        (swap! findings conj {:path path
                              :kind :unsupported-predicate
                              :message "regex schema :re is outside katamari.types core"})
        ":string")
      (do
        (swap! findings conj {:path path
                              :kind :unsupported-predicate
                              :message (str "unsupported Malli keyword schema '" schema "'")})
        ":any"))

    (symbol? schema)
    (let [s (str schema)]
      (case s
        "string?" ":string"
        "boolean?" ":boolean"
        "int?" ":int"
        "number?" ":number"
        "keyword?" ":keyword"
        "symbol?" ":symbol"
        "nil?" ":nil"
        "any?" ":any"
        "pos-int?"
        (do
          (swap! findings conj {:path path
                                :kind :unsupported-predicate
                                :message "predicate pos-int? translated conservatively to [:int {:min 1}]"})
          "[:int {:min 1}]")
        (cond
          (str/ends-with? s "?")
          (do
            (swap! findings conj {:path path
                                  :kind :unsupported-predicate
                                  :message (str "unsupported predicate '" s "'")})
            ":any")
          (transformer-sym? s)
          (do
            (swap! findings conj {:path path
                                  :kind :unsupported-decoder
                                  :message (str "unsupported Malli transformer '" s "'")})
            ":any")
          :else s)))

    (vector? schema)
    (let [head (first schema)]
      (case head
        :int
        (cond
          (= 1 (count schema)) ":int"
          (and (= 2 (count schema)) (map? (second schema)))
          (if-let [os (format-opts (second schema) #{:min :max} path findings)]
            (str "[:int " os "]")
            ":int")
          :else
          (do
            (swap! findings conj {:path path :kind :parse-error :message "malformed :int schema"})
            ":any"))

        :map
        (let [has-opts? (map? (second schema))
              mopts (when has-opts? (format-opts (second schema) #{:closed} path findings))
              entries (if has-opts? (subvec schema 2) (subvec schema 1))
              parts (cond-> [":map"] mopts (conj mopts))
              parts (reduce
                      (fn [acc entry]
                        (cond
                          (not (vector? entry))
                          (do
                            (swap! findings conj {:path path
                                                  :kind :parse-error
                                                  :message "malformed :map field entry; expected vector [key opts? schema]"})
                            acc)
                          (or (< (count entry) 2) (> (count entry) 3))
                          (do
                            (swap! findings conj {:path (push-path path (pr-str (first entry)))
                                                  :kind :parse-error
                                                  :message "malformed :map field entry; expected [key opts? schema]"})
                            acc)
                          (and (= (count entry) 3) (not (map? (nth entry 1))))
                          (do
                            (swap! findings conj {:path (push-path path (pr-str (nth entry 0)))
                                                  :kind :parse-error
                                                  :message "expected options map as second element of map field entry"})
                            acc)
                          :else
                          (let [k (nth entry 0)
                                fpath (push-path path (pr-str k))
                                has-fopts? (and (= 3 (count entry)) (map? (nth entry 1)))
                                fopts (when has-fopts? (nth entry 1))
                                opt-val (:optional fopts)
                                _ (when has-fopts?
                                    (doseq [[fk fv] fopts]
                                      (cond
                                        (= fk :optional)
                                        (when-not (boolean? fv)
                                          (swap! findings conj {:path (push-path fpath (pr-str fk))
                                                                :kind :parse-error
                                                                :message (str "expected boolean for :optional, got " (pr-str fv))}))
                                        (and (keyword? fk)
                                             (or (= (namespace fk) "decode") (= (namespace fk) "encode")))
                                        (swap! findings conj {:path (push-path fpath (pr-str fk))
                                                              :kind :unsupported-decoder
                                                              :message (str "decoder/encoder property " fk " is not part of katamari.types")})
                                        :else
                                        (swap! findings conj {:path (push-path fpath (pr-str fk))
                                                              :kind :lossy-conversion
                                                              :message (str "dropped unsupported map field option " fk)}))))
                                opt? (true? opt-val)
                                fs (translate-schema (if has-fopts? (nth entry 2) (nth entry 1)) fpath findings)]
                            (conj acc (if opt?
                                        (str "[" (pr-str k) " {:optional true} " fs "]")
                                        (str "[" (pr-str k) " " fs "]"))))))
                      parts
                      entries)]
          (str "[" (str/join " " parts) "]"))

        :vector
        (let [epath (push-path path "0")]
          (cond
            (and (= 3 (count schema)) (map? (nth schema 1)))
            (let [vopts (format-opts (nth schema 1) #{:min :max} path findings)
                  es (translate-schema (nth schema 2) epath findings)]
              (if vopts (str "[:vector " vopts " " es "]") (str "[:vector " es "]")))
            (= 2 (count schema))
            (str "[:vector " (translate-schema (nth schema 1) epath findings) "]")
            :else
            (do
              (swap! findings conj {:path path :kind :parse-error :message "malformed :vector schema"})
              ":any")))

        :set
        (if (= 2 (count schema))
          (str "[:set " (translate-schema (nth schema 1) (push-path path "0") findings) "]")
          (do
            (swap! findings conj {:path path :kind :parse-error :message "malformed :set schema"})
            ":any"))

        :sequential
        (if (= 2 (count schema))
          (str "[:sequential " (translate-schema (nth schema 1) (push-path path "0") findings) "]")
          (do
            (swap! findings conj {:path path :kind :parse-error :message "malformed :sequential schema"})
            ":any"))

        :maybe
        (if (= 2 (count schema))
          (str "[:maybe " (translate-schema (nth schema 1) path findings) "]")
          (do
            (swap! findings conj {:path path :kind :parse-error :message "malformed :maybe schema"})
            ":any"))

        :or
        (if (>= (count schema) 2)
          (str "[:or "
               (str/join " " (map-indexed (fn [i b] (translate-schema b (push-path path (str (inc i))) findings))
                                          (subvec schema 1)))
               "]")
          (do
            (swap! findings conj {:path path :kind :parse-error :message "malformed :or schema"})
            ":any"))

        :enum
        (let [has-opts? (and (>= (count schema) 2) (map? (second schema)))
              vals (if has-opts? (subvec schema 2) (subvec schema 1))
              start-idx (if has-opts? 2 1)]
          (when has-opts?
            (doseq [[k _] (second schema)]
              (if (and (keyword? k) (or (= (namespace k) "decode") (= (namespace k) "encode")))
                (swap! findings conj {:path (push-path path (pr-str k))
                                      :kind :unsupported-decoder
                                      :message (str "decoder/encoder property " k " is not part of katamari.types")})
                (swap! findings conj {:path (push-path path (pr-str k))
                                      :kind :lossy-conversion
                                      :message (str "dropped unsupported :enum option " k)}))))
          (if (seq vals)
            (let [kept (loop [i 0 acc []]
                         (if (>= i (count vals))
                           acc
                           (let [v (nth vals i)
                                 scalar? (or (nil? v) (boolean? v) (integer? v)
                                             (keyword? v) (string? v) (symbol? v))]
                             (if scalar?
                               (let [tok (if (symbol? v)
                                           (str "'" (pr-str v))
                                           (pr-str v))]
                                 (recur (inc i) (conj acc tok)))
                               (do
                                 (swap! findings conj {:path (push-path path (str (+ start-idx i)))
                                                       :kind :lossy-conversion
                                                       :message "dropped unsupported compound :enum member"})
                                 (recur (inc i) acc))))))]
              (if (seq kept)
                (str "[:enum " (str/join " " kept) "]")
                (do
                  (swap! findings conj {:path path :kind :parse-error :message "malformed :enum schema"})
                  ":any")))
            (do
              (swap! findings conj {:path path :kind :parse-error :message "malformed :enum schema"})
              ":any")))

        :=
        (if (= 2 (count schema))
          (let [v (nth schema 1)
                scalar? (or (nil? v) (boolean? v) (integer? v)
                            (keyword? v) (string? v) (symbol? v))]
            (if scalar?
              (let [tok (if (symbol? v)
                          (str "'" (pr-str v))
                          (pr-str v))]
                (str "[:= " tok "]"))
              (do
                (swap! findings conj {:path path :kind :lossy-conversion :message "unsupported non-scalar := literal"})
                ":any")))
          (do
            (swap! findings conj {:path path :kind :parse-error :message "malformed := schema"})
            ":any"))

        :=>
        (if (and (= 3 (count schema)) (vector? (nth schema 1)))
          (let [cat (nth schema 1)
                arg-items (if (and (vector? cat) (= :cat (first cat))) (subvec cat 1) cat)
                args-s (map-indexed (fn [i a] (translate-schema a (push-path path (str "arg-" i)) findings)) arg-items)
                ret-s (translate-schema (nth schema 2) (push-path path "ret") findings)]
            (str "[:-> " (str/join " " (concat args-s [ret-s])) "]"))
          (do
            (swap! findings conj {:path path :kind :parse-error :message "malformed :=> schema"})
            ":any"))

        :->
        (if (>= (count schema) 2)
          (str "[:-> "
               (str/join " " (map-indexed (fn [i a] (translate-schema a (push-path path (str (inc i))) findings))
                                          (subvec schema 1)))
               "]")
          (do
            (swap! findings conj {:path path :kind :parse-error :message "malformed :-> schema"})
            ":any"))

        :ref
        (if (= 2 (count schema))
          (let [v (nth schema 1)]
            (cond
              (symbol? v) (str "[:ref " (pr-str (str v)) "]")
              (or (string? v) (keyword? v)) (str "[:ref " (pr-str v) "]")
              :else (do
                      (swap! findings conj {:path path :kind :parse-error :message "malformed :ref schema"})
                      ":any")))
          (do
            (swap! findings conj {:path path :kind :parse-error :message "malformed :ref schema"})
            ":any"))

        (:fn :re :and)
        (do
          (swap! findings conj {:path path
                                :kind :unsupported-predicate
                                :message (str "Malli schema '" head "' is outside katamari.types core")})
          ":any")

        (do
          (swap! findings conj {:path path
                                :kind :unsupported-predicate
                                :message (str "unsupported Malli constructor '" head "'")})
          ":any")))

    (and (seq? schema) (= 'fn (first schema)))
    (do
      (swap! findings conj {:path path
                            :kind :unsupported-predicate
                            :message "custom fn predicate is outside katamari.types core"})
      ":any")

    (and (seq? schema) (= 'm/schema (first schema)))
    (translate-schema (second schema) path findings)

    (and (seq? schema) (or (= 'm/decoder (first schema)) (= 'm/encoder (first schema))))
    (do
      (swap! findings conj {:path (push-path path ":malli/transform")
                            :kind :unsupported-decoder
                            :message (str (first schema) " requires runtime transformation unsupported by katamari.types")})
      (translate-schema (second schema) path findings))

    :else
    (do
      (swap! findings conj {:path path
                            :kind :lossy-conversion
                            :message "unsupported schema form mapped to :any"})
      ":any")))

(defn import-schema
  "Translate a single Malli schema data form into {:emitted-source str :findings vec}."
  ([schema] (import-schema schema "[]"))
  ([schema path]
   (let [findings (atom [])
         src (translate-schema schema path findings)]
     {:emitted-source src
      :findings @findings})))

(defn import-source
  "Import Malli declarations from Clojure source text via the Katamari importer.
   Returns {:emitted-source str :findings [{:path str :kind kw :message str}]}."
  [src]
  (jolt.comp/malli-import-source src))
