(ns workload.g2
  (:require [workload.common :as c]
            [workload.gazunhoum :as n0]
            [workload.kurme :as n1]
            [workload.lailnorra :as n2]
            [workload.pajaple :as n3]
            [workload.zetreildri :as n4]
            [workload.palhoul :as n5]
            [workload.vanplun :as n6]
            [workload.nomdouk :as n7]
            [workload.kidor :as n8]
            [workload.govou :as n9]
            [workload.trusrokplai :as n10]
            [workload.trulzou :as n11]
            [workload.heintron :as n12]
            [workload.saintertreil :as n13]
            [workload.leksou :as n14]
            [workload.zouvolplo :as n15]
            [workload.gaimbreldru :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
