(ns workload.g6
  (:require [workload.common :as c]
            [workload.zaisstabram :as n0]
            [workload.pleikgra :as n1]
            [workload.pairstabra :as n2]
            [workload.kliktom :as n3]
            [workload.kouli :as n4]
            [workload.keidabam :as n5]
            [workload.houvir :as n6]
            [workload.jarnei :as n7]
            [workload.koukein :as n8]
            [workload.tito :as n9]
            [workload.drousski :as n10]
            [workload.stoplol :as n11]
            [workload.zeisdan :as n12]
            [workload.stapa :as n13]
            [workload.maismaibaik :as n14]
            [workload.keipomkal :as n15]
            [workload.trateinos :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
