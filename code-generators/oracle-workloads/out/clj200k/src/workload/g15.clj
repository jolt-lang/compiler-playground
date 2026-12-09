(ns workload.g15
  (:require [workload.common :as c]
            [workload.fousovo :as n0]
            [workload.poumtirtei :as n1]
            [workload.trisbolfoul :as n2]
            [workload.vadais :as n3]
            [workload.gredo :as n4]
            [workload.migrom :as n5]
            [workload.skulsour :as n6]
            [workload.pombreigra :as n7]
            [workload.nousnilfi :as n8]
            [workload.komirhoun :as n9]
            [workload.greimrain :as n10]
            [workload.greilmalfi :as n11]
            [workload.pober :as n12]
            [workload.veirna :as n13]
            [workload.joulanzal :as n14]
            [workload.giseishus :as n15]
            [workload.grastoummen :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
