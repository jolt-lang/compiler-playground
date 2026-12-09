(ns workload.g19
  (:require [workload.common :as c]
            [workload.kousgrergeil :as n0]
            [workload.grainzen :as n1]
            [workload.nouktei :as n2]
            [workload.menstai :as n3]
            [workload.zopousei :as n4]
            [workload.veikfan :as n5]
            [workload.finkour :as n6]
            [workload.koustei :as n7]
            [workload.lounnol :as n8]
            [workload.femoupair :as n9]
            [workload.gibai :as n10]
            [workload.drustoumvu :as n11]
            [workload.daskam :as n12]
            [workload.braspeil :as n13]
            [workload.zailesko :as n14]
            [workload.jonpla :as n15]
            [workload.neikeim :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
