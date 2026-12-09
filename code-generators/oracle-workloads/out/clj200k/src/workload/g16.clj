(ns workload.g16
  (:require [workload.common :as c]
            [workload.soukdanzar :as n0]
            [workload.jigistrei :as n1]
            [workload.nifei :as n2]
            [workload.namsei :as n3]
            [workload.stouneikmuk :as n4]
            [workload.grollei :as n5]
            [workload.tigosdei :as n6]
            [workload.maismogreik :as n7]
            [workload.fantuhe :as n8]
            [workload.geimplak :as n9]
            [workload.baimna :as n10]
            [workload.klasral :as n11]
            [workload.pleiktomtrun :as n12]
            [workload.zaskilak :as n13]
            [workload.jeiklam :as n14]
            [workload.zuspouskir :as n15]
            [workload.beitaik :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
