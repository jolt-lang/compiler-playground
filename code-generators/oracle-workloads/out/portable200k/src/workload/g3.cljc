(ns workload.g3
  (:require [workload.common :as c]
            [workload.gakbrai :as n0]
            [workload.ratri :as n1]
            [workload.demem :as n2]
            [workload.stemsa :as n3]
            [workload.drogok :as n4]
            [workload.lamhel :as n5]
            [workload.stountaikta :as n6]
            [workload.tinbro :as n7]
            [workload.raplaimfuk :as n8]
            [workload.fobofem :as n9]
            [workload.folimsto :as n10]
            [workload.grolnamvu :as n11]
            [workload.jaizaveim :as n12]
            [workload.braitremil :as n13]
            [workload.traiva :as n14]
            [workload.klatral :as n15]
            [workload.lufoukplo :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
