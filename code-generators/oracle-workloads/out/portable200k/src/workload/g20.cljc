(ns workload.g20
  (:require [workload.common :as c]
            [workload.brumplouha :as n0]
            [workload.breku :as n1]
            [workload.benhor :as n2]
            [workload.jaidei :as n3]
            [workload.plaihesza :as n4]
            [workload.resanklou :as n5]
            [workload.jeijas :as n6]
            [workload.stunsu :as n7]
            [workload.hesdoungel :as n8]
            [workload.kliklo :as n9]
            [workload.padrebrai :as n10]
            [workload.brofuszou :as n11]
            [workload.susstimdou :as n12]
            [workload.mammol :as n13]
            [workload.zebramte :as n14]
            [workload.klisdan :as n15]
            [workload.plailstu :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
