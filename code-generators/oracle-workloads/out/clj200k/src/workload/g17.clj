(ns workload.g17
  (:require [workload.common :as c]
            [workload.solfeirbrai :as n0]
            [workload.keisa :as n1]
            [workload.fubro :as n2]
            [workload.draske :as n3]
            [workload.skosneirstos :as n4]
            [workload.zeikour :as n5]
            [workload.veikneindoun :as n6]
            [workload.stontreil :as n7]
            [workload.trossaigral :as n8]
            [workload.foukbrastak :as n9]
            [workload.kojaiksoum :as n10]
            [workload.farhai :as n11]
            [workload.sujoul :as n12]
            [workload.deinstu :as n13]
            [workload.plorplous :as n14]
            [workload.tairva :as n15]
            [workload.bektrabrein :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
