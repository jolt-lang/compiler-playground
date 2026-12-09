(ns workload.g20
  (:require [workload.common :as c]
            [workload.haimounbreis :as n0]
            [workload.plaindol :as n1]
            [workload.skailoultri :as n2]
            [workload.staifus :as n3]
            [workload.seifeifas :as n4]
            [workload.romen :as n5]
            [workload.dogranskous :as n6]
            [workload.vareinstin :as n7]
            [workload.sasklanvek :as n8]
            [workload.moumklokbru :as n9]
            [workload.neirou :as n10]
            [workload.klouknerom :as n11]
            [workload.plaihais :as n12]
            [workload.mammol :as n13]
            [workload.drusti :as n14]
            [workload.poulnasas :as n15]
            [workload.drerplo :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
