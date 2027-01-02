(ns jvm-interop-probe)

;; Run this file unchanged with clojure -M, Chez Jolt and Blood Jolt.
;; Compare stderr as well as the return values and observable mutations.
(set! *warn-on-reflection* true)

(defn remove-value [^java.util.ArrayList xs x] (.remove xs x))
(defn remove-index [^java.util.ArrayList xs x] (.remove xs (int x)))

(defn removal [f]
  (let [xs (java.util.ArrayList.)]
    (.add xs (int 1))
    (.add xs (int 8))
    [(f xs (int 1)) (vec xs)]))

(defn title-size [e]
  (let [s (:title e)]
    (when (string? s) (.length (.trim s)))))

(defn hinted-size [e]
  (let [s (:title e)]
    (when (string? s) (.length (.trim ^String s)))))

(defn append-object [x] (str (.append (StringBuilder.) x)))
(defn append-chars [^chars x] (str (.append (StringBuilder.) x)))
(defn as-string [x] (String/valueOf x))
(defn as-chars [^chars x] (String/valueOf x))
(defn encode [^String s enc] (.getBytes s enc))
(defn encode-name [^String s ^String enc] (.getBytes s enc))
(defn output-field [] System/out)
(defn builder [^String s] (StringBuilder. s))
(defn builder-length [^StringBuilder b] (.length b))

(defn display [^String s]
  (if (.startsWith s "[C@") :array-identity s))

(prn :remove-value (removal remove-value) :remove-index (removal remove-index))
(let [s "🏕" e {:title (str " " s " ")}]
  (prn :lengths [(title-size e) (hinted-size e) (.length s) (count s)
                 (.length (StringBuilder. s))]))
(let [cs (char-array "ok")]
  (prn :append [(display (append-object cs)) (display (append-chars cs))])
  (prn :value-of [(display (as-string cs)) (display (as-chars cs))]))
(prn :nil [(as-string nil)
           (try (as-chars nil) (catch NullPointerException _ :npe))
           (try (String/valueOf nil) (catch NullPointerException _ :npe))])
(prn :bytes [(seq (encode "ok" "UTF-8")) (seq (encode-name "ok" "UTF-8"))])
(prn :members [(some? (output-field)) (builder-length (builder "abc"))
               (try (builder nil) (catch Throwable e (.getSimpleName (class e))))])

;; Run separately with -e because the JVM compiler rejects this form.
;; (str (.append (StringBuilder.) (byte 97)))
