(ns workload.g15
  (:require [workload.common :as c]
            [workload.fufakklol :as n0]
            [workload.koumvail :as n1]
            [workload.beistei :as n2]
            [workload.stoumsteimnom :as n3]
            [workload.doutubal :as n4]
            [workload.dilplulbre :as n5]
            [workload.lozounlil :as n6]
            [workload.mimjunlouk :as n7]
            [workload.tosto :as n8]
            [workload.feto :as n9]
            [workload.rabei :as n10]
            [workload.horstouza :as n11]
            [workload.jolplai :as n12]
            [workload.draifes :as n13]
            [workload.feimkeir :as n14]
            [workload.neinhun :as n15]
            [workload.bektrai :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
