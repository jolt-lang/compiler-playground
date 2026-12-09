(ns workload.g14
  (:require [workload.common :as c]
            [workload.skemlolhoun :as n0]
            [workload.trobi :as n1]
            [workload.jasjoun :as n2]
            [workload.jipum :as n3]
            [workload.lohai :as n4]
            [workload.lektain :as n5]
            [workload.trelres :as n6]
            [workload.braljansor :as n7]
            [workload.jurkeiroul :as n8]
            [workload.beilnamu :as n9]
            [workload.brotrollor :as n10]
            [workload.foklouvo :as n11]
            [workload.meinei :as n12]
            [workload.rainhom :as n13]
            [workload.plantaisdi :as n14]
            [workload.drabrouklai :as n15]
            [workload.hepor :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
