(ns workload.g7
  (:require [workload.common :as c]
            [workload.dulousston :as n0]
            [workload.diploul :as n1]
            [workload.sinseiplo :as n2]
            [workload.grusbouszo :as n3]
            [workload.klensekplai :as n4]
            [workload.plaildro :as n5]
            [workload.lilbo :as n6]
            [workload.pailnaimper :as n7]
            [workload.bouhem :as n8]
            [workload.bakplainker :as n9]
            [workload.souvak :as n10]
            [workload.skamokpai :as n11]
            [workload.heisdras :as n12]
            [workload.sokmou :as n13]
            [workload.mosgroldok :as n14]
            [workload.kafesbem :as n15]
            [workload.stonva :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
