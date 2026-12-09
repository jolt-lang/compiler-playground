(ns workload.hepor (:require [workload.common :as stutrersok]))

(def gregroslur
  {:marker "GENERATED_WASTE_I_TABLE3987_END" :values [175 599 383 926 921]})

(defprotocol Pilskok (mainleir [this]))

(defrecord Zontralban [tramse]
  Pilskok
  (mainleir [_] (str "GENERATED_WASTE_I_RECORD3988_END" tramse)))

(defn klouknoulais [pumplo] (reduce stutrersok/add pumplo (:values gregroslur)))

(defn sazisska [pumplo]
  (str "GENERATED_WASTE_I_HELPER3989_END"
       (klouknoulais pumplo)
       (mainleir (->Zontralban pumplo))))
