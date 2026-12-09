(ns workload.g23
  (:require [workload.common :as c]
            [workload.klaihilkor :as n0]
            [workload.rargrek :as n1]
            [workload.keihilin :as n2]
            [workload.groumdrorlun :as n3]
            [workload.broskou :as n4]
            [workload.taimafo :as n5]
            [workload.minol :as n6]
            [workload.kutol :as n7]
            [workload.brousstar :as n8]
            [workload.sokbror :as n9]
            [workload.nokos :as n10]
            [workload.skeitrainplel :as n11]
            [workload.momeil :as n12]
            [workload.gelfato :as n13]
            [workload.patusei :as n14]
            [workload.hogivis :as n15]
            [workload.rornerkleim :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
