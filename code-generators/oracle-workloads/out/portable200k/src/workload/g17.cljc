(ns workload.g17
  (:require [workload.common :as c]
            [workload.rusdram :as n0]
            [workload.brogruksan :as n1]
            [workload.zosrei :as n2]
            [workload.hisklikus :as n3]
            [workload.vaidafi :as n4]
            [workload.regrei :as n5]
            [workload.brairtem :as n6]
            [workload.braigil :as n7]
            [workload.pisklar :as n8]
            [workload.kleram :as n9]
            [workload.damgrein :as n10]
            [workload.movaimbra :as n11]
            [workload.skoufoha :as n12]
            [workload.ploumja :as n13]
            [workload.stugou :as n14]
            [workload.grumforlou :as n15]
            [workload.kailzis :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
