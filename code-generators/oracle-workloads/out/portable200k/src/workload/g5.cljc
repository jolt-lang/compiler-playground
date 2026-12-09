(ns workload.g5
  (:require [workload.common :as c]
            [workload.zompontri :as n0]
            [workload.veirgi :as n1]
            [workload.vairplous :as n2]
            [workload.kibo :as n3]
            [workload.palnustal :as n4]
            [workload.trosdra :as n5]
            [workload.houskarple :as n6]
            [workload.lomnelzan :as n7]
            [workload.jiskai :as n8]
            [workload.trosmukjur :as n9]
            [workload.kainklakrom :as n10]
            [workload.daplaiskem :as n11]
            [workload.nulousko :as n12]
            [workload.saimnain :as n13]
            [workload.vourlebreir :as n14]
            [workload.trekplihos :as n15]
            [workload.laitraibram :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
