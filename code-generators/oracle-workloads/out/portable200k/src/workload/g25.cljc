(ns workload.g25
  (:require [workload.common :as c]
            [workload.voplomgrai :as n0]
            [workload.beisponsta :as n1]
            [workload.skoulstenhas :as n2]
            [workload.lumunon :as n3]
            [workload.zalstaklar :as n4]
            [workload.keilu :as n5]
            [workload.golalfaim :as n6]
            [workload.zormoute :as n7]
            [workload.kemei :as n8]
            [workload.nakoumklul :as n9]
            [workload.dusne :as n10]
            [workload.lokrouljo :as n11]
            [workload.fodein :as n12]
            [workload.goso :as n13]
            [workload.braikvounmos :as n14]
            [workload.paldraim :as n15]
            [workload.gilvaspa :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
