(ns workload.g16
  (:require [workload.common :as c]
            [workload.nurserfei :as n0]
            [workload.zirsko :as n1]
            [workload.klofusbai :as n2]
            [workload.sutrubra :as n3]
            [workload.maibemjul :as n4]
            [workload.kozeirdreil :as n5]
            [workload.bresmu :as n6]
            [workload.samnou :as n7]
            [workload.zeklou :as n8]
            [workload.drestem :as n9]
            [workload.stukfadir :as n10]
            [workload.zoupla :as n11]
            [workload.broutibai :as n12]
            [workload.veifainel :as n13]
            [workload.kessta :as n14]
            [workload.pemfoumgo :as n15]
            [workload.samgreik :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
