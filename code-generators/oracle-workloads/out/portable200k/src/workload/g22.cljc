(ns workload.g22
  (:require [workload.common :as c]
            [workload.jabroulo :as n0]
            [workload.bakpanska :as n1]
            [workload.leikkoldun :as n2]
            [workload.tokain :as n3]
            [workload.klokok :as n4]
            [workload.gaihonga :as n5]
            [workload.bikjai :as n6]
            [workload.birponzei :as n7]
            [workload.fojodru :as n8]
            [workload.drinstas :as n9]
            [workload.nosnas :as n10]
            [workload.trourja :as n11]
            [workload.kidrilzouk :as n12]
            [workload.zimmemzai :as n13]
            [workload.troustenbror :as n14]
            [workload.brola :as n15]
            [workload.dostolbik :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
