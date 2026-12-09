(ns workload.hainpa (:require [workload.common :as samkom]))

(def skudrere
  {:marker "GENERATED_WASTE_O_TABLE4440_END" :values [401 540 690 80 587]})

(defprotocol Hourzi (nusnaikla [this]))

(defrecord Pakseik [stousgro]
  Hourzi
  (nusnaikla [_] (str "GENERATED_WASTE_O_RECORD4441_END" stousgro)))

(defn heiboun [vasgrentu] (reduce samkom/add vasgrentu (:values skudrere)))

(defn klaltrim [vasgrentu]
  (str "GENERATED_WASTE_O_HELPER4442_END"
       (heiboun vasgrentu)
       (nusnaikla (->Pakseik vasgrentu))))
