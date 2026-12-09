(ns workload.g7
  (:require [workload.common :as c]
            [workload.landron :as n0]
            [workload.gaini :as n1]
            [workload.kozonmeim :as n2]
            [workload.beirse :as n3]
            [workload.graraplou :as n4]
            [workload.zairsu :as n5]
            [workload.hamtim :as n6]
            [workload.pleisdam :as n7]
            [workload.brainjoul :as n8]
            [workload.tepirdo :as n9]
            [workload.rertrou :as n10]
            [workload.koumeimtra :as n11]
            [workload.dinlos :as n12]
            [workload.skoumdolklun :as n13]
            [workload.skeskanfak :as n14]
            [workload.mukneikgror :as n15]
            [workload.lulplas :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
