(ns workload.g23
  (:require [workload.common :as c]
            [workload.klara :as n0]
            [workload.zouvas :as n1]
            [workload.tromheis :as n2]
            [workload.zokdroukgrei :as n3]
            [workload.jorsondu :as n4]
            [workload.polnunrur :as n5]
            [workload.zoma :as n6]
            [workload.zoudrokdror :as n7]
            [workload.drutiskeik :as n8]
            [workload.treho :as n9]
            [workload.fohon :as n10]
            [workload.breingraikplak :as n11]
            [workload.rorstim :as n12]
            [workload.dumskou :as n13]
            [workload.drosei :as n14]
            [workload.mailvoukdran :as n15]
            [workload.draigo :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
