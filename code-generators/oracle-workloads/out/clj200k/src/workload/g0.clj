(ns workload.g0
  (:require [workload.common :as c]
            [workload.jokoum :as n0]
            [workload.groknai :as n1]
            [workload.runpuk :as n2]
            [workload.dalgourmou :as n3]
            [workload.buntris :as n4]
            [workload.kurfam :as n5]
            [workload.paklaijoum :as n6]
            [workload.vaiplam :as n7]
            [workload.plastassouk :as n8]
            [workload.tramompis :as n9]
            [workload.brufapar :as n10]
            [workload.staiplom :as n11]
            [workload.nakaitru :as n12]
            [workload.hemplo :as n13]
            [workload.beirkok :as n14]
            [workload.pasgribreik :as n15]
            [workload.nenjo :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
