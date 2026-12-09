(ns workload.g18
  (:require [workload.common :as c]
            [workload.hirbaimtros :as n0]
            [workload.nakhaibra :as n1]
            [workload.greizanplaim :as n2]
            [workload.kogai :as n3]
            [workload.skomsti :as n4]
            [workload.graidudreis :as n5]
            [workload.klodorze :as n6]
            [workload.zeirnei :as n7]
            [workload.bredruta :as n8]
            [workload.drummeisbren :as n9]
            [workload.zesplanlor :as n10]
            [workload.pombal :as n11]
            [workload.gustreil :as n12]
            [workload.trasbroun :as n13]
            [workload.skalkleiso :as n14]
            [workload.taikboun :as n15]
            [workload.suhok :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
