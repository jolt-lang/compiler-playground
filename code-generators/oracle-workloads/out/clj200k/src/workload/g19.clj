(ns workload.g19
  (:require [workload.common :as c]
            [workload.pipurskein :as n0]
            [workload.drousrailza :as n1]
            [workload.fugana :as n2]
            [workload.droulvul :as n3]
            [workload.brojoujo :as n4]
            [workload.fegousver :as n5]
            [workload.gimleir :as n6]
            [workload.bikgrerbal :as n7]
            [workload.mikstar :as n8]
            [workload.keilneisaim :as n9]
            [workload.beiklou :as n10]
            [workload.plaklo :as n11]
            [workload.paldrokplem :as n12]
            [workload.grorsaisdrir :as n13]
            [workload.bonnokgrim :as n14]
            [workload.bralgis :as n15]
            [workload.treklel :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
