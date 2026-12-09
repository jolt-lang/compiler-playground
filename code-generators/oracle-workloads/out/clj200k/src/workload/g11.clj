(ns workload.g11
  (:require [workload.common :as c]
            [workload.braiskair :as n0]
            [workload.plokdrouk :as n1]
            [workload.vomtamhais :as n2]
            [workload.kloklaram :as n3]
            [workload.zerairnoun :as n4]
            [workload.gradeslom :as n5]
            [workload.plombun :as n6]
            [workload.stiskeis :as n7]
            [workload.zolhaistok :as n8]
            [workload.jabrou :as n9]
            [workload.keiplassan :as n10]
            [workload.kaidrou :as n11]
            [workload.timur :as n12]
            [workload.zaizolfuk :as n13]
            [workload.skamko :as n14]
            [workload.bamjoklos :as n15]
            [workload.vildumdran :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
