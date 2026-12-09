(ns workload.g21
  (:require [workload.common :as c]
            [workload.skozondren :as n0]
            [workload.brimstouhais :as n1]
            [workload.supel :as n2]
            [workload.rikgrak :as n3]
            [workload.toummo :as n4]
            [workload.lalfum :as n5]
            [workload.stunjirtri :as n6]
            [workload.gegal :as n7]
            [workload.pikklo :as n8]
            [workload.bromdi :as n9]
            [workload.vekju :as n10]
            [workload.trokher :as n11]
            [workload.grarboulstak :as n12]
            [workload.ferdidrur :as n13]
            [workload.sanpoun :as n14]
            [workload.klaimon :as n15]
            [workload.plaikstabral :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
