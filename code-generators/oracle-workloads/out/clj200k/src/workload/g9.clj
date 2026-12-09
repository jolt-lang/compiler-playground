(ns workload.g9
  (:require [workload.common :as c]
            [workload.brukbebei :as n0]
            [workload.peigour :as n1]
            [workload.timtrei :as n2]
            [workload.rimzumklu :as n3]
            [workload.breindapol :as n4]
            [workload.klole :as n5]
            [workload.farkeis :as n6]
            [workload.meiklaim :as n7]
            [workload.raplitain :as n8]
            [workload.drilvodrus :as n9]
            [workload.stigrim :as n10]
            [workload.kamrai :as n11]
            [workload.doheilstai :as n12]
            [workload.zaimtro :as n13]
            [workload.planzos :as n14]
            [workload.giska :as n15]
            [workload.bapouhe :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
