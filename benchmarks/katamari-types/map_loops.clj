(ns map-loops)

;; All three loops compute n². The first reads both fields. The second
;; inlines a private producer, branches on its tag and ignores one field.
(defn two-fields [n]
  (loop [i 0 s 0]
    (if (< i n)
      (let [m {:x i :y (inc i)}]
        (recur (inc i) (+ s (+ (:x m) (:y m)))))
      s)))

(defn- event [i]
  {:kind :small :value (+ i (inc i)) :unused (bit-and i 1023)})

(defn tagged [n]
  (loop [i 0 s 0]
    (if (< i n)
      (let [m (event i)]
        (recur (inc i) (+ s (if (= :small (:kind m)) (:value m) 0))))
      s)))

(defn scalar [n]
  (loop [i 0 s 0]
    (if (< i n)
      (recur (inc i) (+ s (+ i (inc i))))
      s)))

(defn -main []
  (dotimes [j 12]
    (let [n (+ 500000 j)
          start (System/nanoTime)
          a (two-fields n)
          t1 (System/nanoTime)
          b (tagged n)
          t2 (System/nanoTime)
          c (scalar n)
          t3 (System/nanoTime)]
      (prn [n a b c (- t1 start) (- t2 t1) (- t3 t2)]))))
