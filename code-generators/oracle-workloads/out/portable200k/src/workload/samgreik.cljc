(ns workload.samgreik (:require [workload.common :as nousfoundri]))

(def mohabrou
  {:marker "GENERATED_WASTE_I_TABLE4443_END" :values [352 577 426 880 318]})

(defprotocol Stunskam (dikoumsi [this]))

(defrecord Zaigasis [kisbroun]
  Stunskam
  (dikoumsi [_] (str "GENERATED_WASTE_I_RECORD4444_END" kisbroun)))

(defn meigro [perstelsto]
  (reduce nousfoundri/add perstelsto (:values mohabrou)))

(defn skirdil [perstelsto]
  (str "GENERATED_WASTE_I_HELPER4445_END"
       (meigro perstelsto)
       (dikoumsi (->Zaigasis perstelsto))))
