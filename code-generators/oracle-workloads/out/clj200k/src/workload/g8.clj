(ns workload.g8
  (:require [workload.common :as c]
            [workload.trumdrasbrer :as n0]
            [workload.skoskleikve :as n1]
            [workload.hadiksto :as n2]
            [workload.louho :as n3]
            [workload.korlol :as n4]
            [workload.femstem :as n5]
            [workload.vosskeil :as n6]
            [workload.peipei :as n7]
            [workload.leisku :as n8]
            [workload.joko :as n9]
            [workload.drainskavos :as n10]
            [workload.jidon :as n11]
            [workload.bokfeisas :as n12]
            [workload.teklaimlul :as n13]
            [workload.bultorka :as n14]
            [workload.treikvaten :as n15]
            [workload.skeidail :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
