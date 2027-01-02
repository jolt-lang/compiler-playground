;; Pure CLJS Malli schema importer for katamari.types (0.1.0).
;; Translates Malli data schemas and source strings into reviewable katamari.types
;; definitions and reports unsupported predicates/decoders with exact paths.

(ns katamari.types.malli
  (:require [clojure.string :as str]))

(defn- push-path [base seg]
  (if (or (empty? base) (= base "[]"))
    (str "[" seg "]")
    (let [inner (if (and (str/starts-with? base "[") (str/ends-with? base "]"))
                  (subs base 1 (dec (count base)))
                  base)]
      (str "[" inner " " seg "]"))))

(defn- transformer-sym? [text]
  (or (str/starts-with? text "mt/")
      (str/includes? text "transformer")
      (= text "m/decoder")
      (= text "m/encoder")))

(defn- finding [path kind message]
  {:path path :kind kind :message message})

;; =============================================================================
;; Small source reader preserving regexes, metadata, and symbol/keyword text
;; =============================================================================

(defn- ws? [ch]
  (or (= ch " ") (= ch "\t") (= ch "\n") (= ch "\r") (= ch ",")))

(defn- delim? [ch]
  (or (ws? ch) (= ch "(") (= ch ")") (= ch "[") (= ch "]")
      (= ch "{") (= ch "}") (= ch "\"") (= ch ";")))

(defn- skip-ws [src i n]
  (loop [pos i]
    (if (>= pos n)
      pos
      (let [ch (subs src pos (inc pos))]
        (cond
          (ws? ch) (recur (inc pos))
          (= ch ";")
          (let [nl (loop [j pos]
                     (if (or (>= j n) (= (subs src j (inc j)) "\n"))
                       j
                       (recur (inc j))))]
            (recur (inc nl)))
          :else pos)))))

(defn- read-string-tok [src start n]
  (loop [pos (inc start)]
    (if (>= pos n)
      [{:kind :string :raw (subs src start n)} n]
      (let [ch (subs src pos (inc pos))]
        (cond
          (= ch "\\") (recur (min n (+ pos 2)))
          (= ch "\"") [{:kind :string :raw (subs src start (inc pos))} (inc pos)]
          :else (recur (inc pos)))))))

(defn- read-regex-tok [src start n]
  (loop [pos (+ start 2)]
    (if (>= pos n)
      [{:kind :regex :raw (subs src start n)} n]
      (let [ch (subs src pos (inc pos))]
        (cond
          (= ch "\\") (recur (min n (+ pos 2)))
          (= ch "\"") [{:kind :regex :raw (subs src start (inc pos))} (inc pos)]
          :else (recur (inc pos)))))))

(defn- digit-in-base? [ch base]
  (let [code (.charCodeAt ch 0)
        v (cond
            (and (>= code 48) (<= code 57)) (- code 48)
            (and (>= code 65) (<= code 90)) (+ 10 (- code 65))
            (and (>= code 97) (<= code 122)) (+ 10 (- code 97))
            :else -1)]
    (and (>= v 0) (< v base))))

(defn- int-body? [body]
  (let [n (count body)]
    (cond
      (= n 0) false
      (= body "0") true
      (re-matches #"^[1-9][0-9]*$" body) true
      (re-matches #"^0[0-7]+$" body) true
      (re-matches #"^0[xX][0-9a-fA-F]+$" body) true
      :else
      (if-let [m (re-matches #"^([1-9][0-9]?)[rR]([0-9a-zA-Z]+)$" body)]
        (let [base (js/parseInt (nth m 1) 10)
              digits (nth m 2)]
          (and (>= base 2)
               (<= base 36)
               (loop [i 0]
                 (if (>= i (count digits))
                   true
                   (if (digit-in-base? (subs digits i (inc i)) base)
                     (recur (inc i))
                     false)))))
        false))))

(defn- strip-sign [raw]
  (if (and (> (count raw) 0)
           (let [c (subs raw 0 1)]
             (or (= c "+") (= c "-"))))
    (subs raw 1)
    raw))

(defn- int-literal? [raw]
  (int-body? (strip-sign raw)))

(defn- number-literal? [raw]
  (let [body (strip-sign raw)
        n (count body)]
    (cond
      (= n 0) false
      (int-body? body) true
      (and (not (str/includes? body "r"))
           (not (str/includes? body "R"))
           (str/ends-with? body "N"))
      (int-body? (subs body 0 (dec n)))
      (re-matches #"^[0-9]+/[0-9]+$" body)
      (let [den (second (str/split body #"/"))]
        (boolean (re-find #"[1-9]" den)))
      (and (re-matches #"^[0-9]+(\.[0-9]*)?([eE][+-]?[0-9]+)?M?$" body)
           (boolean (re-find #"[.eEM]" body)))
      true
      :else false)))

(defn- read-atom-tok [src start n]
  (loop [pos start]
    (if (or (>= pos n) (delim? (subs src pos (inc pos))))
      (let [raw (subs src start pos)]
        (cond
          (str/starts-with? raw ":") [{:kind :keyword :raw raw} pos]
          (= raw "nil") [{:kind :nil :raw raw} pos]
          (or (= raw "true") (= raw "false")) [{:kind :boolean :raw raw} pos]
          (number-literal? raw) [{:kind :number :raw raw} pos]
          :else [{:kind :symbol :raw raw} pos]))
      (recur (inc pos)))))

(declare read-form)

(defn- read-coll [src start n close-ch kind]
  (loop [pos start
         items []]
    (let [p (skip-ws src pos n)]
      (cond
        (>= p n) [{:kind kind :items items} p]
        (= (subs src p (inc p)) close-ch) [{:kind kind :items items} (inc p)]
        :else
        (let [[node next-pos] (read-form src p n)]
          (recur (if (= next-pos p) (inc p) next-pos)
                 (conj items node)))))))

(defn- read-form [src i n]
  (let [p (skip-ws src i n)]
    (if (>= p n)
      [nil p]
      (let [ch (subs src p (inc p))
            nxt (if (< (inc p) n) (subs src (inc p) (+ p 2)) "")]
        (cond
          (= ch "(") (read-coll src (inc p) n ")" :list)
          (= ch "[") (read-coll src (inc p) n "]" :vector)
          (= ch "{") (read-coll src (inc p) n "}" :map)
          (= ch "\"") (read-string-tok src p n)
          (= ch "^")
          (let [[m p1] (read-form src (inc p) n)
                [target p2] (read-form src p1 n)]
            [{:kind :meta :meta m :target target} p2])
          (and (= ch "#") (= nxt "\"")) (read-regex-tok src p n)
          (and (= ch "#") (= nxt "{")) (read-coll src (+ p 2) n "}" :set)
          (= ch "'")
          (let [[target p1] (read-form src (inc p) n)]
            [{:kind :quote :target target} p1])
          :else (read-atom-tok src p n))))))

(defn- parse-forms [src]
  (let [n (count src)]
    (loop [pos 0
           forms []]
      (let [p (skip-ws src pos n)]
        (if (>= p n)
          forms
          (let [[node next-pos] (read-form src p n)]
            (recur (if (= next-pos p) (inc p) next-pos)
                   (if (some? node) (conj forms node) forms))))))))

(defn- strip-meta [node]
  (loop [cur node]
    (if (= (:kind cur) :meta)
      (recur (:target cur))
      cur)))

(defn- node-raw [node]
  (let [cur (strip-meta node)]
    (or (:raw cur) "")))

(defn- unwrap-quoted-symbol [node]
  (let [cur (strip-meta node)]
    (cond
      (= (:kind cur) :quote)
      (let [tgt (strip-meta (:target cur))]
        (when (= (:kind tgt) :symbol)
          (:raw tgt)))

      (and (= (:kind cur) :list)
           (= (count (:items cur)) 2)
           (= (node-raw (nth (:items cur) 0)) "quote"))
      (let [tgt (strip-meta (nth (:items cur) 1))]
        (when (= (:kind tgt) :symbol)
          (:raw tgt)))

      :else nil)))

;; =============================================================================
;; AST translation to katamari.types source + findings
;; =============================================================================

(declare translate-node)

(defn- translate-opts-map [node base-path allowed-keys findings-atom label]
  (let [items (:items (strip-meta node))
        n (count items)]
    (loop [i 0
           opts []]
      (if (>= (inc i) n)
        opts
        (let [k (node-raw (nth items i))
              v (node-raw (nth items (inc i)))]
          (cond
            (contains? allowed-keys k)
            (recur (+ i 2) (conj opts (str k " " v)))

            (or (str/starts-with? k ":decode/") (str/starts-with? k ":encode/"))
            (do
              (swap! findings-atom conj
                     (finding (push-path base-path k)
                              :unsupported-decoder
                              (str "decoder/encoder property " k " is not part of katamari.types")))
              (recur (+ i 2) opts))

            :else
            (do
              (swap! findings-atom conj
                     (finding (push-path base-path k)
                              :lossy-conversion
                              (str "dropped unsupported " label " option " k)))
              (recur (+ i 2) opts))))))))

(defn- translate-map-schema [items path findings-atom]
  (let [n (count items)
        has-opts (and (> n 1) (= (:kind (strip-meta (nth items 1))) :map))
        parts (if has-opts
                (let [mopts (translate-opts-map (nth items 1) path #{":closed"} findings-atom ":map")]
                  (if (empty? mopts)
                    [":map"]
                    [":map" (str "{" (str/join " " mopts) "}")]))
                [":map"])
        start-idx (if has-opts 2 1)]
    (loop [idx start-idx
           out parts]
      (if (>= idx n)
        (str "[" (str/join " " out) "]")
        (let [entry (strip-meta (nth items idx))]
          (cond
            (not= (:kind entry) :vector)
            (do
              (swap! findings-atom conj
                     (finding (push-path path (str idx))
                              :parse-error
                              "malformed :map field entry; expected vector [key opts? schema]"))
              (recur (inc idx) out))

            (or (< (count (:items entry)) 2) (> (count (:items entry)) 3))
            (do
              (swap! findings-atom conj
                     (finding (push-path path (str idx))
                              :parse-error
                              "malformed :map field entry; expected [key opts? schema]"))
              (recur (inc idx) out))

            (and (= (count (:items entry)) 3)
                 (not= (:kind (strip-meta (nth (:items entry) 1))) :map))
            (do
              (swap! findings-atom conj
                     (finding (push-path path (node-raw (nth (:items entry) 0)))
                              :parse-error
                              "expected options map as second element of map field entry"))
              (recur (inc idx) out))

            :else
            (let [eitems (:items entry)
                  fkey (node-raw (nth eitems 0))
                  fpath (push-path path fkey)
                  has-fopts (= (count eitems) 3)
                  optional? (if has-fopts
                              (let [fo (:items (strip-meta (nth eitems 1)))]
                                (loop [fi 0
                                       opt false]
                                  (if (>= (inc fi) (count fo))
                                    (do
                                      (when (odd? (count fo))
                                        (swap! findings-atom conj
                                               (finding fpath :parse-error
                                                        "odd number of entries in map field options")))
                                      opt)
                                    (let [fk (node-raw (nth fo fi))
                                          fv (node-raw (nth fo (inc fi)))]
                                      (cond
                                        (= fk ":optional")
                                        (cond
                                          (= fv "true") (recur (+ fi 2) true)
                                          (= fv "false") (recur (+ fi 2) false)
                                          :else
                                          (do
                                            (swap! findings-atom conj
                                                   (finding (push-path fpath fk) :parse-error
                                                            (str "expected boolean for :optional, got '" fv "'")))
                                            (recur (+ fi 2) opt)))
                                        (or (str/starts-with? fk ":decode/")
                                            (str/starts-with? fk ":encode/"))
                                        (do
                                          (swap! findings-atom conj
                                                 (finding (push-path fpath fk)
                                                          :unsupported-decoder
                                                          (str "decoder/encoder property " fk " is not part of katamari.types")))
                                          (recur (+ fi 2) opt))
                                        :else
                                        (do
                                          (swap! findings-atom conj
                                                 (finding (push-path fpath fk)
                                                          :lossy-conversion
                                                          (str "dropped unsupported map field option " fk)))
                                          (recur (+ fi 2) opt)))))))
                              false)
                  sch-idx (if has-fopts 2 1)
                  fs (translate-node (nth eitems sch-idx) fpath findings-atom)]
              (recur (inc idx)
                     (conj out (if optional?
                                 (str "[" fkey " {:optional true} " fs "]")
                                 (str "[" fkey " " fs "]")))))))))))

(defn- translate-vector-node [items path findings-atom]
  (if (empty? items)
    ":any"
    (let [head (node-raw (nth items 0))
          n (count items)]
      (case head
        ":int"
        (cond
          (= n 1) ":int"
          (and (= n 2) (= (:kind (strip-meta (nth items 1))) :map))
          (let [opts (translate-opts-map (nth items 1) path #{":min" ":max"} findings-atom ":int")]
            (if (empty? opts) ":int" (str "[:int {" (str/join " " opts) "}]")))
          :else
          (do
            (swap! findings-atom conj (finding path :parse-error "malformed :int schema"))
            ":any"))

        ":map"
        (translate-map-schema items path findings-atom)

        ":vector"
        (let [epath (push-path path "0")]
          (cond
            (= n 3)
            (let [vopts (translate-opts-map (nth items 1) path #{":min" ":max"} findings-atom ":vector")
                  es (translate-node (nth items 2) epath findings-atom)]
              (if (empty? vopts)
                (str "[:vector " es "]")
                (str "[:vector {" (str/join " " vopts) "} " es "]")))
            (= n 2)
            (str "[:vector " (translate-node (nth items 1) epath findings-atom) "]")
            :else
            (do
              (swap! findings-atom conj (finding path :parse-error "malformed :vector schema"))
              ":any")))

        ":set"
        (if (= n 2)
          (str "[:set " (translate-node (nth items 1) (push-path path "0") findings-atom) "]")
          (do
            (swap! findings-atom conj (finding path :parse-error "malformed :set schema"))
            ":any"))

        ":sequential"
        (if (= n 2)
          (str "[:sequential " (translate-node (nth items 1) (push-path path "0") findings-atom) "]")
          (do
            (swap! findings-atom conj (finding path :parse-error "malformed :sequential schema"))
            ":any"))

        ":maybe"
        (if (= n 2)
          (str "[:maybe " (translate-node (nth items 1) path findings-atom) "]")
          (do
            (swap! findings-atom conj (finding path :parse-error "malformed :maybe schema"))
            ":any"))

        ":or"
        (if (>= n 2)
          (let [bs (map-indexed (fn [idx item]
                                  (translate-node item (push-path path (str (inc idx))) findings-atom))
                                (rest items))]
            (str "[:or " (str/join " " bs) "]"))
          (do
            (swap! findings-atom conj (finding path :parse-error "malformed :or schema"))
            ":any"))

        ":enum"
        (let [has-opts (and (>= n 2) (= (:kind (strip-meta (nth items 1))) :map))
              start-idx (if has-opts 2 1)
              _ (when has-opts
                  (translate-opts-map (nth items 1) path #{} findings-atom ":enum"))]
          (if (< start-idx n)
            (let [kept (loop [i start-idx acc []]
                         (if (>= i n)
                           acc
                           (if-let [qsym (unwrap-quoted-symbol (nth items i))]
                             (recur (inc i) (conj acc (str "'" qsym)))
                             (let [mnode (strip-meta (nth items i))
                                   mk (:kind mnode)
                                   mraw (or (:raw mnode) "")
                                   scalar? (or (= mk :nil)
                                               (= mk :boolean)
                                               (= mk :keyword)
                                               (= mk :string)
                                               (= mk :symbol)
                                               (and (= mk :number) (int-literal? mraw)))]
                               (if scalar?
                                 (let [tok (if (= mk :symbol)
                                             (str "'" mraw)
                                             (node-raw (nth items i)))]
                                   (recur (inc i) (conj acc tok)))
                                 (do
                                   (swap! findings-atom conj (finding (push-path path (str i))
                                                                      :lossy-conversion
                                                                      "dropped unsupported compound :enum member"))
                                   (recur (inc i) acc)))))))]
              (if (seq kept)
                (str "[:enum " (str/join " " kept) "]")
                (do
                  (swap! findings-atom conj (finding path :parse-error "malformed :enum schema"))
                  ":any")))
            (do
              (swap! findings-atom conj (finding path :parse-error "malformed :enum schema"))
              ":any")))

        ":="
        (if (= n 2)
          (if-let [qsym (unwrap-quoted-symbol (nth items 1))]
            (str "[:= '" qsym "]")
            (let [mnode (strip-meta (nth items 1))
                  mk (:kind mnode)
                  mraw (or (:raw mnode) "")
                  scalar? (or (= mk :nil)
                              (= mk :boolean)
                              (= mk :keyword)
                              (= mk :string)
                              (= mk :symbol)
                              (and (= mk :number) (int-literal? mraw)))]
              (if scalar?
                (let [tok (if (= mk :symbol)
                            (str "'" mraw)
                            (node-raw (nth items 1)))]
                  (str "[:= " tok "]"))
                (do
                  (swap! findings-atom conj (finding path :lossy-conversion "unsupported non-scalar := literal"))
                  ":any"))))
          (do
            (swap! findings-atom conj (finding path :parse-error "malformed := schema"))
            ":any"))

        ":=>"
        (if (and (= n 3) (= (:kind (strip-meta (nth items 1))) :vector))
          (let [cat-node (strip-meta (nth items 1))
                citems (:items cat-node)
                start-idx (if (and (seq citems) (= (node-raw (first citems)) ":cat")) 1 0)
                arg-strs (loop [i start-idx
                                acc []]
                           (if (>= i (count citems))
                             acc
                             (recur (inc i)
                                    (conj acc (translate-node (nth citems i)
                                                              (push-path path (str "arg-" i))
                                                              findings-atom)))))
                ret-str (translate-node (nth items 2) (push-path path "ret") findings-atom)]
            (str "[:-> " (str/join " " (conj arg-strs ret-str)) "]"))
          (do
            (swap! findings-atom conj (finding path :parse-error "malformed :=> schema"))
            ":any"))

        ":->"
        (if (>= n 2)
          (let [parts (map-indexed (fn [idx item]
                                     (translate-node item (push-path path (str (inc idx))) findings-atom))
                                   (rest items))]
            (str "[:-> " (str/join " " parts) "]"))
          (do
            (swap! findings-atom conj (finding path :parse-error "malformed :-> schema"))
            ":any"))

        ":ref"
        (if (= n 2)
          (if-let [qsym (unwrap-quoted-symbol (nth items 1))]
            (str "[:ref " (pr-str qsym) "]")
            (let [mnode (strip-meta (nth items 1))
                  mk (:kind mnode)]
              (cond
                (= mk :symbol) (str "[:ref " (pr-str (:raw mnode)) "]")
                (or (= mk :string) (= mk :keyword)) (str "[:ref " (node-raw (nth items 1)) "]")
                :else (do
                        (swap! findings-atom conj (finding path :parse-error "malformed :ref schema"))
                        ":any"))))
          (do
            (swap! findings-atom conj (finding path :parse-error "malformed :ref schema"))
            ":any"))

        (":fn" ":re" ":and")
        (do
          (swap! findings-atom conj
                 (finding path :unsupported-predicate
                          (str "Malli schema '" head "' is outside katamari.types core")))
          ":any")

        (do
          (swap! findings-atom conj
                 (finding path :unsupported-predicate
                          (str "unsupported Malli constructor '" head "'")))
          ":any")))))

(defn- translate-list-node [items path findings-atom]
  (if (empty? items)
    (do
      (swap! findings-atom conj
             (finding path :unsupported-predicate "unsupported list schema form"))
      ":any")
    (let [head (node-raw (nth items 0))
          n (count items)]
      (cond
        (and (= head "m/schema") (>= n 2))
        (translate-node (nth items 1) path findings-atom)

        (and (or (= head "m/decoder") (= head "m/encoder")) (>= n 2))
        (do
          (swap! findings-atom conj
                 (finding (push-path path ":malli/transform")
                          :unsupported-decoder
                          (str head " requires runtime transformation unsupported by katamari.types")))
          (when (>= n 3)
            (let [tx (node-raw (nth items 2))]
              (when (transformer-sym? tx)
                (swap! findings-atom conj
                       (finding (push-path path ":malli/transform")
                                :unsupported-decoder
                                (str "unsupported transformer " tx))))))
          (translate-node (nth items 1) path findings-atom))

        (= head "fn")
        (do
          (swap! findings-atom conj
                 (finding path :unsupported-predicate
                          "custom fn predicate is outside katamari.types core"))
          ":any")

        :else
        (do
          (swap! findings-atom conj
                 (finding path :unsupported-predicate "unsupported list schema form"))
          ":any")))))

(defn- translate-node [node path findings-atom]
  (let [nid (strip-meta node)]
    (case (:kind nid)
      :keyword
      (let [kw (:raw nid)]
        (cond
          (contains? #{":any" ":nil" ":boolean" ":int" ":number" ":string" ":keyword" ":symbol"} kw) kw
          (= kw ":pos-int")
          (do
            (swap! findings-atom conj
                   (finding path :lossy-conversion "translated :pos-int to [:int {:min 1}]"))
            "[:int {:min 1}]")
          (= kw ":re")
          (do
            (swap! findings-atom conj
                   (finding path :unsupported-predicate "regex schema :re is outside katamari.types core"))
            ":string")
          :else
          (do
            (swap! findings-atom conj
                   (finding path :unsupported-predicate (str "unsupported Malli keyword schema '" kw "'")))
            ":any")))

      :symbol
      (let [sym (:raw nid)]
        (cond
          (= sym "string?") ":string"
          (= sym "boolean?") ":boolean"
          (= sym "int?") ":int"
          (= sym "number?") ":number"
          (= sym "keyword?") ":keyword"
          (= sym "symbol?") ":symbol"
          (= sym "nil?") ":nil"
          (= sym "any?") ":any"
          (= sym "pos-int?")
          (do
            (swap! findings-atom conj
                   (finding path :unsupported-predicate
                            "predicate pos-int? translated conservatively to [:int {:min 1}]"))
            "[:int {:min 1}]")
          (str/ends-with? sym "?")
          (do
            (swap! findings-atom conj
                   (finding path :unsupported-predicate (str "unsupported predicate '" sym "'")))
            ":any")
          (transformer-sym? sym)
          (do
            (swap! findings-atom conj
                   (finding path :unsupported-decoder (str "unsupported Malli transformer '" sym "'")))
            ":any")
          :else sym))

      :regex
      (do
        (swap! findings-atom conj
               (finding path :unsupported-predicate "regex predicate is outside katamari.types core"))
        ":string")

      :vector
      (translate-vector-node (:items nid) path findings-atom)

      :list
      (translate-list-node (:items nid) path findings-atom)

      (do
        (swap! findings-atom conj
               (finding path :lossy-conversion "unsupported schema form mapped to :any"))
        ":any"))))

(defn- find-malli-meta-schema [meta-node]
  (let [mn (strip-meta meta-node)]
    (when (= (:kind mn) :map)
      (let [items (:items mn)]
        (loop [i 0]
          (when (< (inc i) (count items))
            (if (= (node-raw (nth items i)) ":malli/schema")
              (nth items (inc i))
              (recur (+ i 2)))))))))

(defn import-source
  "Translates a Malli schema source string into {:emitted-source str :findings [...]}.
   Reports unsupported predicates, decoders, and transformers with exact paths."
  [src]
  (let [findings (atom [])
        emitted (atom [])
        forms (parse-forms src)]
    (doseq [root forms]
      (when (= (:kind (strip-meta root)) :list)
        (let [items (:items (strip-meta root))
              n (count items)]
          (when (pos? n)
            (let [head (node-raw (nth items 0))]
              (cond
                (and (= head "def") (>= n 3))
                (let [nm (node-raw (nth items 1))
                      rhs-idx (if (and (>= n 4) (= (:kind (strip-meta (nth items 2))) :string)) 3 2)
                      rhs (strip-meta (nth items rhs-idx))]
                  (if (and (= (:kind rhs) :list) (seq (:items rhs)))
                    (let [ritems (:items rhs)
                          rhead (node-raw (nth ritems 0))]
                      (cond
                        (or (= rhead "m/decoder") (= rhead "m/encoder"))
                        (let [tx-msg (if (>= (count ritems) 3) (node-raw (nth ritems 2)) "transformer")]
                          (swap! findings conj
                                 (finding (str "[" nm " :malli/transform]")
                                          :unsupported-decoder
                                          (str rhead " with " tx-msg " is not imported into katamari.types"))))
                        (and (= rhead "m/schema") (>= (count ritems) 2))
                        (let [body (translate-node (nth ritems 1) (str "[" nm "]") findings)]
                          (swap! emitted conj (str "(t/def " nm " " body ")")))
                        :else
                        (let [body (translate-node rhs (str "[" nm "]") findings)]
                          (swap! emitted conj (str "(t/def " nm " " body ")")))))
                    (let [body (translate-node rhs (str "[" nm "]") findings)]
                      (swap! emitted conj (str "(t/def " nm " " body ")")))))

                (and (or (= head "defn") (= head "defn-")) (>= n 3))
                (let [nm (node-raw (nth items 1))
                      meta-schema (loop [cur (nth items 1)]
                                    (when (= (:kind cur) :meta)
                                      (or (find-malli-meta-schema (:meta cur))
                                          (recur (:target cur)))))
                      idx (if (and (< 2 n) (= (:kind (strip-meta (nth items 2))) :string)) 3 2)
                      has-attr (and (< idx n) (= (:kind (strip-meta (nth items idx))) :map))
                      attr-schema (when has-attr (find-malli-meta-schema (nth items idx)))
                      body-idx (if has-attr (inc idx) idx)
                      trailing-schema (when (and (< body-idx n)
                                                 (> n (inc body-idx))
                                                 (= (:kind (strip-meta (nth items body-idx))) :list)
                                                 (= (:kind (strip-meta (nth items (dec n)))) :map))
                                        (find-malli-meta-schema (nth items (dec n))))
                      schema-node (or trailing-schema attr-schema meta-schema)]
                  (when schema-node
                    (let [sig (translate-node schema-node (str "[" nm " :malli/schema]") findings)]
                      (swap! emitted conj (str ";; " nm " {::t/sig " sig "}")))))

                (and (= head "m/=>") (>= n 3))
                (let [nm (node-raw (nth items 1))
                      sig (translate-node (nth items 2) (str "[" nm " :m/=>]") findings)]
                  (swap! emitted conj (str ";; " nm " {::t/sig " sig "}")))))))))
    {:emitted-source (str/join "\n" @emitted)
     :findings @findings}))

(defn import-schema
  "Translates a quoted Malli schema data form into {:emitted-source str :findings [...]}."
  ([schema-form] (import-schema schema-form "[]"))
  ([schema-form path]
   (let [nodes (parse-forms (pr-str schema-form))
         findings (atom [])
         emitted (if (seq nodes)
                   (translate-node (first nodes) path findings)
                   "")]
     {:emitted-source emitted
      :findings @findings})))
