(ns workload.g4
  (:require [workload.common :as c]
            [workload.kaldirha :as n0]
            [workload.mebu :as n1]
            [workload.klakstak :as n2]
            [workload.brusful :as n3]
            [workload.fobres :as n4]
            [workload.daive :as n5]
            [workload.geskuk :as n6]
            [workload.donol :as n7]
            [workload.beploun :as n8]
            [workload.demloudrou :as n9]
            [workload.bukvafon :as n10]
            [workload.fourveis :as n11]
            [workload.plounsko :as n12]
            [workload.fovim :as n13]
            [workload.fanfousin :as n14]
            [workload.zisfo :as n15]
            [workload.katoun :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
