(ns workload.g13
  (:require [workload.common :as c]
            [workload.simhou :as n0]
            [workload.trinbusto :as n1]
            [workload.gribem :as n2]
            [workload.nefarbe :as n3]
            [workload.pamskairplour :as n4]
            [workload.seimbousje :as n5]
            [workload.paigarmem :as n6]
            [workload.klailrerge :as n7]
            [workload.pleilalni :as n8]
            [workload.skoudasdain :as n9]
            [workload.dalstal :as n10]
            [workload.zainmaski :as n11]
            [workload.doulidrom :as n12]
            [workload.stenklis :as n13]
            [workload.bainni :as n14]
            [workload.neimdrei :as n15]
            [workload.pokbeilla :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
