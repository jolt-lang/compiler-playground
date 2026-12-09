(ns workload.g21
  (:require [workload.common :as c]
            [workload.grolzalgail :as n0]
            [workload.skergouskan :as n1]
            [workload.kuklouske :as n2]
            [workload.jeiskodrou :as n3]
            [workload.bomfaldrul :as n4]
            [workload.vellokte :as n5]
            [workload.kalklelleil :as n6]
            [workload.gokhanke :as n7]
            [workload.munstorlou :as n8]
            [workload.brougrir :as n9]
            [workload.metrair :as n10]
            [workload.pluldreir :as n11]
            [workload.daplas :as n12]
            [workload.noplelzais :as n13]
            [workload.lurzair :as n14]
            [workload.tastral :as n15]
            [workload.kedrol :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
