(ns workload.g24
  (:require [workload.common :as c]
            [workload.toumzomko :as n0]
            [workload.doumgrom :as n1]
            [workload.dender :as n2]
            [workload.skitei :as n3]
            [workload.dritrukma :as n4]
            [workload.leirdrokpak :as n5]
            [workload.faldo :as n6]
            [workload.brourgrumzol :as n7]
            [workload.klandas :as n8]
            [workload.steikkei :as n9]
            [workload.sainneiplen :as n10]
            [workload.klisjos :as n11]
            [workload.mailjouk :as n12]
            [workload.zeikjubrei :as n13]
            [workload.branplon :as n14]
            [workload.himnispleil :as n15]
            [workload.skumhoro :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
