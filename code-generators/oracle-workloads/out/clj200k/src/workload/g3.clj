(ns workload.g3
  (:require [workload.common :as c]
            [workload.kibreisklal :as n0]
            [workload.burgra :as n1]
            [workload.stopaskek :as n2]
            [workload.saisstalroum :as n3]
            [workload.mupeha :as n4]
            [workload.staisbreinpu :as n5]
            [workload.trarloum :as n6]
            [workload.klalpai :as n7]
            [workload.poreimon :as n8]
            [workload.fobofem :as n9]
            [workload.nisplo :as n10]
            [workload.lomais :as n11]
            [workload.reirrun :as n12]
            [workload.galfemak :as n13]
            [workload.haikvomnaim :as n14]
            [workload.nartroungrum :as n15]
            [workload.klemplol :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
