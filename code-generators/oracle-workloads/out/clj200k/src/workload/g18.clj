(ns workload.g18
  (:require [workload.common :as c]
            [workload.klarva :as n0]
            [workload.vombreiga :as n1]
            [workload.kilirkli :as n2]
            [workload.zofimdo :as n3]
            [workload.numsil :as n4]
            [workload.neirlein :as n5]
            [workload.ploltromboun :as n6]
            [workload.polgreisai :as n7]
            [workload.nesomham :as n8]
            [workload.housgrourko :as n9]
            [workload.dukpludri :as n10]
            [workload.kinli :as n11]
            [workload.leibral :as n12]
            [workload.fesnuntaik :as n13]
            [workload.teiklim :as n14]
            [workload.tairzaiku :as n15]
            [workload.damdeir :as idle]))

(defn run [x]
  (c/pipeline x [n0/run n1/run n2/run n3/run n4/run n5/run n6/run n7/run n8/run
                 n9/run n10/run n11/run n12/run n13/run n14/run n15/run]))
