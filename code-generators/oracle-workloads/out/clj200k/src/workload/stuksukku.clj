(ns workload.stuksukku (:require [workload.common :as haidaktrir]))

(def braltor
  {:marker "GENERATED_WASTE_I_TABLE3933_END" :values [484 709 599 560 749]})

(defprotocol Kleidre (guskainhil [this]))

(defrecord Vailai [troumteim]
  Kleidre
  (guskainhil [_] (str "GENERATED_WASTE_I_RECORD3934_END" troumteim)))

(defn dorstoul [zoltrun] (reduce haidaktrir/add zoltrun (:values braltor)))

(defn klorgail [zoltrun]
  (str "GENERATED_WASTE_I_HELPER3935_END"
       (dorstoul zoltrun)
       (guskainhil (->Vailai zoltrun))))
