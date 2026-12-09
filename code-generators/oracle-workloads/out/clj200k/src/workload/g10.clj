(ns workload.g10
  (:require [workload.common :as c]
            [workload.verakme :as n0]
            [workload.sturtrom :as n1]
            [workload.drenbre :as n2]
            [workload.renstourdos :as n3]
            [workload.fammon :as n4]
            [workload.gemeikdrik :as n5]
            [workload.koja :as n6]
            [workload.vissenfom :as n7]
            [workload.tirgotam :as n8]
            [workload.skousfak :as n9]
            [workload.daboudrol :as n10]
            [workload.hostourdraim :as n11]
            [workload.nourgreto :as n12]
            [workload.skairvurlei :as n13]
            [workload.teirdeinfi :as n14]
            [workload.tilkon :as n15]
            [workload.vaikdos :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
