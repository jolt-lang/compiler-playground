(ns partial.unused
  (:require [partial.util :as util]))

;; Sentinel namespace: MUST NEVER be loaded, read, or initialized during normal
;; CLI runs or optional-feature runs. Any eager loader or broken bundler that
;; initializes this namespace will emit INIT|partial.unused and fail the harness.
(util/record-init! "partial.unused")

(def sentinel-loaded true)

(def heavy-lookup-table
  {:k0 101 :k1 211 :k2 307 :k3 401 :k4 503 :k5 601 :k6 701 :k7 809
   :k8 907 :k9 1009 :k10 1103 :k11 1201 :k12 1301 :k13 1409 :k14 1511 :k15 1601
   :k16 1709 :k17 1801 :k18 1901 :k19 2003 :k20 2111 :k21 2203 :k22 2309 :k23 2411})

(defn unused-transform [xs factor]
  (mapv (fn [x] (util/norm (+ (* x factor) (get heavy-lookup-table :k7 0)))) xs))

(defn unused-matrix-step [rows cols seed]
  (loop [r 0 acc (util/norm seed)]
    (if (< r rows)
      (let [row-sum (loop [c 0 s 0]
                      (if (< c cols)
                        (recur (inc c) (util/norm (+ s (* (inc r) (inc c) 13))))
                        s))]
        (recur (inc r) (util/mix-int acc row-sum)))
      acc)))

(defn unused-report [seed]
  (let [base (unused-transform (vec (range 32)) (+ 3 (mod seed 17)))
        step (unused-matrix-step 16 16 seed)]
    {:sentinel sentinel-loaded
     :checksum (util/mix-int (util/checksum-ints base) step)}))
