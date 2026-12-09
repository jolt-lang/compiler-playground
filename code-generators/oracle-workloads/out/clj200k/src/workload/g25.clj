(ns workload.g25
  (:require [workload.common :as c]
            [workload.feimmein :as n0]
            [workload.zikenklur :as n1]
            [workload.bogon :as n2]
            [workload.stondraik :as n3]
            [workload.zunkutro :as n4]
            [workload.saikjol :as idle]))

(defn run [x] (c/pipeline x [n0/run n1/run n2/run n3/run n4/run]))
