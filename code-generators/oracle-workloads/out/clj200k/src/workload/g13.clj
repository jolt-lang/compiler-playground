(ns workload.g13
  (:require [workload.common :as c]
            [workload.rimsikpleis :as n0]
            [workload.dreitrin :as n1]
            [workload.pleildrol :as n2]
            [workload.skairsto :as n3]
            [workload.hunplai :as n4]
            [workload.resbrei :as n5]
            [workload.zagoktram :as n6]
            [workload.siste :as n7]
            [workload.sobreijas :as n8]
            [workload.stonfuksai :as n9]
            [workload.planal :as n10]
            [workload.stanfamis :as n11]
            [workload.laplantu :as n12]
            [workload.laklukbum :as n13]
            [workload.giltusklol :as n14]
            [workload.tirstaisbruk :as n15]
            [workload.bonzeigra :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
