(ns workload.g24
  (:require [workload.common :as c]
            [workload.drival :as n0]
            [workload.poupodreik :as n1]
            [workload.tostutus :as n2]
            [workload.naiste :as n3]
            [workload.dumumnouk :as n4]
            [workload.klunaiplei :as n5]
            [workload.vosbrenstas :as n6]
            [workload.tonvenrou :as n7]
            [workload.valtreis :as n8]
            [workload.korskoskei :as n9]
            [workload.starbevas :as n10]
            [workload.toutonpou :as n11]
            [workload.juma :as n12]
            [workload.plokbirjul :as n13]
            [workload.brumlugrom :as n14]
            [workload.kouktram :as n15]
            [workload.grastoulan :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
