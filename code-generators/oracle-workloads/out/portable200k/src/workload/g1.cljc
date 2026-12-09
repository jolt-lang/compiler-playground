(ns workload.g1
  (:require [workload.common :as c]
            [workload.vimfoul :as n0]
            [workload.narplousskain :as n1]
            [workload.reinjaim :as n2]
            [workload.jollisnai :as n3]
            [workload.raista :as n4]
            [workload.farar :as n5]
            [workload.vonstin :as n6]
            [workload.zoumpeik :as n7]
            [workload.houve :as n8]
            [workload.gruboukzi :as n9]
            [workload.hesda :as n10]
            [workload.stesbratru :as n11]
            [workload.somkes :as n12]
            [workload.pebron :as n13]
            [workload.gasbosa :as n14]
            [workload.vouva :as n15]
            [workload.skomdor :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
