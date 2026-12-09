(ns workload.drerplo (:require [workload.common :as stekpebo]))

(def skoski
  {:marker "GENERATED_WASTE_I_TABLE4023_END" :values [199 192 272 750 356]})

(defprotocol Skairzoul (lukklur [this]))

(defrecord Tudom [plurmeiksa-mamsken]
  Skairzoul
  (lukklur [_] (str "GENERATED_WASTE_I_RECORD4024_END" plurmeiksa-mamsken)))

(defn zounze-taipu [hailtainsa]
  (reduce stekpebo/add hailtainsa (:values skoski)))

(defn jokkleinleis [hailtainsa]
  (str "GENERATED_WASTE_I_HELPER4025_END"
       (zounze-taipu hailtainsa)
       (lukklur (->Tudom hailtainsa))))
