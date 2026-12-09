(ns workload.g14
  (:require [workload.common :as c]
            [workload.gimkon :as n0]
            [workload.kodamgra :as n1]
            [workload.zeidrais :as n2]
            [workload.kakfel :as n3]
            [workload.horklaik :as n4]
            [workload.haltedra :as n5]
            [workload.fobrodro :as n6]
            [workload.rihor :as n7]
            [workload.zainrikmok :as n8]
            [workload.klabeikbrak :as n9]
            [workload.bruntrom :as n10]
            [workload.roulstairmok :as n11]
            [workload.falil :as n12]
            [workload.vuntro :as n13]
            [workload.gekfounkim :as n14]
            [workload.furfaildum :as n15]
            [workload.saltol :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
