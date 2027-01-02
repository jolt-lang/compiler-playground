(ns partial.optional
  (:require [partial.util :as util]))

(util/record-init! "partial.optional")

(def ^:private categories [:ingest :parse :analyze :plan :emit :verify :ship :audit])

(defprotocol Scorable
  (score-item [this factor]))

(defrecord OptionalRecord [id category metric bonus flags]
  Scorable
  (score-item [this factor]
    (util/norm (+ (* (:metric this) factor)
                  (* (:bonus this) (count (:flags this)))
                  (:id this)))))

(defn- build-flags [v]
  (cond-> []
    (zero? (mod v 2)) (conj :fast)
    (zero? (mod v 3)) (conj :indexed)
    (zero? (mod v 5)) (conj :strict)
    (zero? (mod v 7)) (conj :cached)))

(defn- generate-records [seed n]
  (loop [i 0 out []]
    (if (< i n)
      (let [v (util/norm (+ (* seed 257) (* i 389) 41))
            cat (nth categories (mod v (count categories)))
            metric (inc (mod v 409))
            bonus (mod (+ v (* i 17)) 53)
            flags (build-flags (+ v i))]
        (recur (inc i) (conj out (->OptionalRecord i cat metric bonus flags))))
      out)))

(defn- index-by-category [records]
  (reduce
   (fn [idx rec]
     (let [c (:category rec)]
       (assoc idx c (conj (get idx c []) rec))))
   {}
   records))

(defn- rank-categories [idx factor]
  (let [scored (for [c (sort-by name (keys idx))
                     :let [recs (get idx c)
                           total (reduce (fn [acc r]
                                           (util/norm (+ acc (score-item r factor))))
                                         0
                                         recs)]]
                 {:category c :count (count recs) :total total})]
    (vec (sort-by (fn [row] [(- (:total row)) (name (:category row))]) scored))))

(defn- digest-ranking [rows]
  (reduce
   (fn [acc {:keys [category count total]}]
     (-> acc
         (util/mix-kw category)
         (util/mix-int count)
         (util/mix-int total)))
   5381
   rows))

(defn- rolling-window-digest [records]
  (let [n (count records)]
    (loop [i 0 acc 19]
      (if (< i n)
        (let [a (nth records i)
              b (nth records (mod (+ i 3) n))
              s (+ (score-item a 3) (score-item b 5))]
          (recur (inc i) (util/mix-int acc s)))
        acc))))

(defn run-optional [seed]
  (let [records (generate-records seed 96)
        idx (index-by-category records)
        ranked (rank-categories idx (+ 7 (mod (abs seed) 11)))
        h1 (digest-ranking ranked)
        h2 (rolling-window-digest records)]
    (util/mix-int h1 h2)))
