(ns workload.g11
  (:require [workload.common :as c]
            [workload.pelei :as n0]
            [workload.ruldrumes :as n1]
            [workload.sounlaikgra :as n2]
            [workload.groksteigal :as n3]
            [workload.grakdragrar :as n4]
            [workload.skumgar :as n5]
            [workload.grorimtrul :as n6]
            [workload.ploustrok :as n7]
            [workload.tosplugral :as n8]
            [workload.dongrol :as n9]
            [workload.fousbrei :as n10]
            [workload.husobom :as n11]
            [workload.hirgeinskak :as n12]
            [workload.niplelna :as n13]
            [workload.foukplun :as n14]
            [workload.raimplemkles :as n15]
            [workload.tepainklir :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
