(ns workload.g6
  (:require [workload.common :as c]
            [workload.margrur :as n0]
            [workload.veilpol :as n1]
            [workload.mosru :as n2]
            [workload.keinpleikveil :as n3]
            [workload.vakskeram :as n4]
            [workload.sokle :as n5]
            [workload.braraim :as n6]
            [workload.plirzeikne :as n7]
            [workload.dromron :as n8]
            [workload.skonnouso :as n9]
            [workload.douldreikgreik :as n10]
            [workload.rokveis :as n11]
            [workload.storhi :as n12]
            [workload.klaihei :as n13]
            [workload.kleitain :as n14]
            [workload.stifigrem :as n15]
            [workload.voumkous :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
