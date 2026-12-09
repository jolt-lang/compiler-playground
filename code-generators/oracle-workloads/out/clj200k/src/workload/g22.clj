(ns workload.g22
  (:require [workload.common :as c]
            [workload.vurmal :as n0]
            [workload.trouressai :as n1]
            [workload.poukneinbun :as n2]
            [workload.trukekhu :as n3]
            [workload.houskasvak :as n4]
            [workload.doustal :as n5]
            [workload.heitou :as n6]
            [workload.staldro :as n7]
            [workload.stounbrous :as n8]
            [workload.trenklai :as n9]
            [workload.fakfai :as n10]
            [workload.didamje :as n11]
            [workload.stamreilhul :as n12]
            [workload.zolbokbo :as n13]
            [workload.paispum :as n14]
            [workload.moumrai :as n15]
            [workload.klaigaimair :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
