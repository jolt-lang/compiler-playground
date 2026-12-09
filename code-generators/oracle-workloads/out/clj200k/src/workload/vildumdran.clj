(ns workload.vildumdran (:require [workload.common :as sisteis]))

(def breipar
  {:marker "GENERATED_WASTE_I_TABLE3969_END" :values [782 800 245 21 31]})

(defprotocol Zonklas (nemkoum [this]))

(defrecord Tradokein [veipeir]
  Zonklas
  (nemkoum [_] (str "GENERATED_WASTE_I_RECORD3970_END" veipeir)))

(defn lomnan [lainfougri-ploltrus]
  (reduce sisteis/add lainfougri-ploltrus (:values breipar)))

(defn grastidru [lainfougri-ploltrus]
  (str "GENERATED_WASTE_I_HELPER3971_END"
       (lomnan lainfougri-ploltrus)
       (nemkoum (->Tradokein lainfougri-ploltrus))))
