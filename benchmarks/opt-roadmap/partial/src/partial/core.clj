(ns partial.core
  (:require [partial.util :as util]))

(util/record-init! "partial.core")

(def ^:private base-tags [:alpha :beta :gamma :delta :epsilon :zeta])

(defn build-entry [seed idx]
  (let [raw (util/norm (+ (* seed 131) (* idx 197) 13))
        tag (nth base-tags (mod raw (count base-tags)))
        weight (inc (mod raw 19))
        score (mod (+ (* idx 37) raw) 997)
        active? (not= 0 (mod (+ raw idx) 5))
        label (str (name tag) "-" idx "-" (mod raw 89))]
    {:id idx
     :tag tag
     :weight weight
     :score score
     :active? active?
     :label label}))

(defn build-dataset [seed n]
  (loop [i 0 acc (transient [])]
    (if (< i n)
      (recur (inc i) (conj! acc (build-entry seed i)))
      (persistent! acc))))

(defn transform-entry [entry]
  (let [adj (+ (* (:weight entry) (:score entry))
               (if (:active? entry) 11 3))]
    (-> entry
        (assoc :tag (util/normalize-tag (:tag entry)))
        (assoc :score (util/norm adj)))))

(defn summarize-by-tag [entries]
  (let [grouped (group-by :tag entries)
        ordered-keys (sort-by name (keys grouped))]
    (reduce
     (fn [acc k]
       (let [xs (get grouped k)
             total (reduce (fn [s e] (util/norm (+ s (util/entry-digest e)))) 0 xs)]
         (util/mix-int (util/mix-kw acc k) total)))
     7
     ordered-keys)))

(defn run-basic [seed]
  (let [entries (build-dataset seed 64)
        active (filterv :active? entries)
        transformed (mapv transform-entry active)
        tag-hash (summarize-by-tag transformed)
        count-hash (util/mix-int tag-hash (count transformed))]
    (util/norm count-hash)))

(defn run-batch [seed iters]
  (loop [i 0 acc (util/norm seed)]
    (if (< i iters)
      (recur (inc i) (util/mix-int acc (run-basic (+ seed i))))
      acc)))
