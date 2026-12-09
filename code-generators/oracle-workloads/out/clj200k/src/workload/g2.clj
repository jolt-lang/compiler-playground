(ns workload.g2
  (:require [workload.common :as c]
            [workload.birteilgos :as n0]
            [workload.nana :as n1]
            [workload.jomunfek :as n2]
            [workload.skuntrokzeir :as n3]
            [workload.tino :as n4]
            [workload.plofoul :as n5]
            [workload.reikpur :as n6]
            [workload.toulho :as n7]
            [workload.kaiva :as n8]
            [workload.saistepok :as n9]
            [workload.jutak :as n10]
            [workload.basska :as n11]
            [workload.gouleti :as n12]
            [workload.hosous :as n13]
            [workload.felzoklai :as n14]
            [workload.fufeinhe :as n15]
            [workload.forklon :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
