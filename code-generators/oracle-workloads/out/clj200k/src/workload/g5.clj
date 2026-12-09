(ns workload.g5
  (:require [workload.common :as c]
            [workload.drunlorveil :as n0]
            [workload.vovas :as n1]
            [workload.meiljei :as n2]
            [workload.skuze :as n3]
            [workload.klorklu :as n4]
            [workload.dipi :as n5]
            [workload.tournotris :as n6]
            [workload.braltouska :as n7]
            [workload.braikma :as n8]
            [workload.peisgorge :as n9]
            [workload.vane :as n10]
            [workload.sargransta :as n11]
            [workload.plorzantrour :as n12]
            [workload.dreilrougri :as n13]
            [workload.malsal :as n14]
            [workload.grono :as n15]
            [workload.stuksukku :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
