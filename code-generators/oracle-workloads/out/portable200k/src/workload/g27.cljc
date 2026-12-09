(ns workload.g27
  (:require [workload.common :as c]
            [workload.plainmos :as n0]
            [workload.boummamle :as n1]
            [workload.tamhour :as n2]
            [workload.trikleingrel :as n3]
            [workload.skakfesfeis :as n4]
            [workload.bokkeik :as n5]
            [workload.hoskou :as n6]
            [workload.brekles :as n7]
            [workload.pohen :as n8]
            [workload.poumpleiso :as n9]
            [workload.feltoummaik :as n10]
            [workload.bifaltais :as n11]
            [workload.verris :as n12]
            [workload.trairvarjain :as n13]
            [workload.steimi :as n14]
            [workload.finbainei :as n15]
            [workload.jailta :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
