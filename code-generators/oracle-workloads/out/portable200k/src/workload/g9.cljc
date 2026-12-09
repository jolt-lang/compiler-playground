(ns workload.g9
  (:require [workload.common :as c]
            [workload.triklu :as n0]
            [workload.skailstopla :as n1]
            [workload.plamjum :as n2]
            [workload.dutrais :as n3]
            [workload.jombairski :as n4]
            [workload.planpi :as n5]
            [workload.vamjoutaik :as n6]
            [workload.gurol :as n7]
            [workload.plarser :as n8]
            [workload.sifeinzo :as n9]
            [workload.veislail :as n10]
            [workload.skaiplaplar :as n11]
            [workload.feimsoulskei :as n12]
            [workload.dourkais :as n13]
            [workload.klanpei :as n14]
            [workload.kluper :as n15]
            [workload.brunpigrair :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
