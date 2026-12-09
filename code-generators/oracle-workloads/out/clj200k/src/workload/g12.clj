(ns workload.g12
  (:require [workload.common :as c]
            [workload.paikga :as n0]
            [workload.domrolgen :as n1]
            [workload.stadromu :as n2]
            [workload.baisklur :as n3]
            [workload.pludulhor :as n4]
            [workload.stoktroul :as n5]
            [workload.hainfair :as n6]
            [workload.rekhos :as n7]
            [workload.koude :as n8]
            [workload.meneltal :as n9]
            [workload.loulfeiplas :as n10]
            [workload.storgoustreik :as n11]
            [workload.stamamam :as n12]
            [workload.klustaim :as n13]
            [workload.munzairvei :as n14]
            [workload.deimna :as n15]
            [workload.troulbik :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
