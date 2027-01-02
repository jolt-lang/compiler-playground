(ns partial.util)

(def MOD 1000000007)

(defonce init-trace (atom []))

(defn record-init! [ns-name]
  (swap! init-trace conj ns-name)
  (println (str "INIT|" ns-name))
  (flush))

(record-init! "partial.util")

(defn norm [x]
  (mod x MOD))

(defn mix-int [h x]
  (norm (+ (* h 31) (norm x) 17)))

(defn mix-str [h s]
  (let [n (count s)]
    (loop [i 0 acc (mix-int h n)]
      (if (< i n)
        (recur (inc i) (mix-int acc (int (.charAt ^String s i))))
        acc))))

(defn mix-kw [h k]
  (mix-str (mix-int h 97) (name k)))

(defn checksum-ints [xs]
  (reduce mix-int 14695981 xs))

(defn normalize-tag [k]
  (keyword (str "norm-" (name k))))

(defn entry-digest [{:keys [id tag weight score active? label]}]
  (-> 23
      (mix-int id)
      (mix-kw tag)
      (mix-int weight)
      (mix-int score)
      (mix-int (if active? 1 0))
      (mix-str label)))
