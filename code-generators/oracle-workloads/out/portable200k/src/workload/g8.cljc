(ns workload.g8
  (:require [workload.common :as c]
            [workload.tondil :as n0]
            [workload.plaibimtol :as n1]
            [workload.klagrodren :as n2]
            [workload.hussohe :as n3]
            [workload.saikvaikrai :as n4]
            [workload.breimnoul :as n5]
            [workload.fouhibraim :as n6]
            [workload.nomzal :as n7]
            [workload.serbra :as n8]
            [workload.troneiklou :as n9]
            [workload.klegi :as n10]
            [workload.plorul :as n11]
            [workload.brostosair :as n12]
            [workload.timzounplen :as n13]
            [workload.geplunskei :as n14]
            [workload.faktrimpas :as n15]
            [workload.drusgailnor :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
