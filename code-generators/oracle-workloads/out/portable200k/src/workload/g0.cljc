(ns workload.g0
  (:require [workload.common :as c]
            [workload.jokoum :as n0]
            [workload.groknai :as n1]
            [workload.runpuk :as n2]
            [workload.grounbabon :as n3]
            [workload.skagrourous :as n4]
            [workload.trovok :as n5]
            [workload.beismaikba :as n6]
            [workload.tosol :as n7]
            [workload.gaisanfam :as n8]
            [workload.brovesstum :as n9]
            [workload.klodre :as n10]
            [workload.plainstohon :as n11]
            [workload.kletraboun :as n12]
            [workload.konhaikbair :as n13]
            [workload.stiloun :as n14]
            [workload.gisleir :as n15]
            [workload.plilska :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
