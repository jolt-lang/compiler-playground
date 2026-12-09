(ns workload.g26
  (:require [workload.common :as c]
            [workload.dimtesfar :as n0]
            [workload.josu :as n1]
            [workload.mosjeir :as n2]
            [workload.grolfek :as n3]
            [workload.radordom :as n4]
            [workload.neilstan :as n5]
            [workload.plouskeil :as n6]
            [workload.kaimvabro :as n7]
            [workload.nostem :as n8]
            [workload.boukvail :as n9]
            [workload.jeisples :as n10]
            [workload.stouknilman :as n11]
            [workload.drougin :as n12]
            [workload.susta :as n13]
            [workload.drokvai :as n14]
            [workload.plourgeispli :as n15]
            [workload.muneir :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
