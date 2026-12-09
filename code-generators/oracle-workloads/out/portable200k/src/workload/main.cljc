(ns workload.main
  (:require [workload.common :as c]
            [workload.g0 :as g0]
            [workload.g1 :as g1]
            [workload.g2 :as g2]
            [workload.g3 :as g3]
            [workload.g4 :as g4]
            [workload.g5 :as g5]
            [workload.g6 :as g6]
            [workload.g7 :as g7]
            [workload.g8 :as g8]
            [workload.g9 :as g9]
            [workload.g10 :as g10]
            [workload.g11 :as g11]
            [workload.g12 :as g12]
            [workload.g13 :as g13]
            [workload.g14 :as g14]
            [workload.g15 :as g15]
            [workload.g16 :as g16]
            [workload.g17 :as g17]
            [workload.g18 :as g18]
            [workload.g19 :as g19]
            [workload.g20 :as g20]
            [workload.g21 :as g21]
            [workload.g22 :as g22]
            [workload.g23 :as g23]
            [workload.g24 :as g24]
            [workload.g25 :as g25]
            [workload.g26 :as g26]
            [workload.g27 :as g27]))

(defn run [input iterations]
  (loop [i 0 v input]
    (if (< i iterations)
      (recur (inc i)
             (c/pipeline (c/norm (+ v i))
                         [g0/run g1/run g2/run g3/run g4/run g5/run g6/run
                          g7/run g8/run g9/run g10/run g11/run g12/run g13/run
                          g14/run g15/run g16/run g17/run g18/run g19/run
                          g20/run g21/run g22/run g23/run g24/run g25/run
                          g26/run g27/run]))
      v)))

(defn arguments [args]
  (let [input
        (parse-long (or (first args) "1"))
        iterations
        (parse-long (or (second args) "1"))]
    (when-not (and (<= (count args) 2)
                   input
                   (<= 0 input 1000002)
                   iterations
                   (<= 1 iterations 1000000))
      (throw (ex-info "INPUT must be 0..1000002; ITERATIONS must be 1..1000000"
                      {})))
    [input iterations]))

(defn -main [& args] (println (apply run (arguments args))))
