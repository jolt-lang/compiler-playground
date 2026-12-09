(ns workload.g1
  (:require [workload.common :as c]
            [workload.bodal :as n0]
            [workload.temjal :as n1]
            [workload.vikklullar :as n2]
            [workload.brunuk :as n3]
            [workload.mainstal :as n4]
            [workload.mamsou :as n5]
            [workload.lonan :as n6]
            [workload.rinfoukai :as n7]
            [workload.porklosdok :as n8]
            [workload.zonvainsei :as n9]
            [workload.rouboveik :as n10]
            [workload.taibremkei :as n11]
            [workload.jalplaimlin :as n12]
            [workload.klamnain :as n13]
            [workload.mulra :as n14]
            [workload.sailti :as n15]
            [workload.nabei :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
