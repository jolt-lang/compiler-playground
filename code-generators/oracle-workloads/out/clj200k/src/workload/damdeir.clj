(ns workload.damdeir (:require [workload.common :as bunplajal]))

(def giveim
  {:marker "GENERATED_WASTE_I_TABLE4011_END" :values [632 143 251 707 83]})

(defprotocol Grutous (grespla [this]))

(defrecord Meszun [vozuli-dainape]
  Grutous
  (grespla [_] (str "GENERATED_WASTE_I_RECORD4012_END" vozuli-dainape)))

(defn rigos [dumroun] (reduce bunplajal/add dumroun (:values giveim)))

(defn gelrair [dumroun]
  (str "GENERATED_WASTE_I_HELPER4013_END"
       (rigos dumroun)
       (grespla (->Meszun dumroun))))
