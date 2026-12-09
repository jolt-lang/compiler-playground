(ns workload.g10
  (:require [workload.common :as c]
            [workload.joubeinhu :as n0]
            [workload.klasbruktras :as n1]
            [workload.goukstoutaik :as n2]
            [workload.zilda :as n3]
            [workload.sakbagos :as n4]
            [workload.gouhourlou :as n5]
            [workload.ramklebrim :as n6]
            [workload.stikuplan :as n7]
            [workload.muzeiktreil :as n8]
            [workload.brile :as n9]
            [workload.muposki :as n10]
            [workload.graleirsou :as n11]
            [workload.greilkohon :as n12]
            [workload.masgoma :as n13]
            [workload.temrege :as n14]
            [workload.staltrenaim :as n15]
            [workload.jouti :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
