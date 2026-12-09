(ns workload.g4
  (:require [workload.common :as c]
            [workload.holdei :as n0]
            [workload.stakplain :as n1]
            [workload.teshamjos :as n2]
            [workload.milgoufu :as n3]
            [workload.klehir :as n4]
            [workload.banmaitreim :as n5]
            [workload.dakzo :as n6]
            [workload.plonplir :as n7]
            [workload.fikro :as n8]
            [workload.skinportem :as n9]
            [workload.foumal :as n10]
            [workload.zoulzeis :as n11]
            [workload.truksten :as n12]
            [workload.peitroukgus :as n13]
            [workload.zogaik :as n14]
            [workload.steivoumdrak :as n15]
            [workload.branfa :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
