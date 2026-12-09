(ns workload.g12
  (:require [workload.common :as c]
            [workload.sounteiri :as n0]
            [workload.tasgrourto :as n1]
            [workload.pounumklon :as n2]
            [workload.grailpir :as n3]
            [workload.renkove :as n4]
            [workload.rokvo :as n5]
            [workload.plupoumrou :as n6]
            [workload.hikrokbeik :as n7]
            [workload.firgru :as n8]
            [workload.rumjek :as n9]
            [workload.stakklo :as n10]
            [workload.trokkleizain :as n11]
            [workload.zeinsterfan :as n12]
            [workload.gralbabrur :as n13]
            [workload.vupousen :as n14]
            [workload.noultronrim :as n15]
            [workload.troumskur :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
