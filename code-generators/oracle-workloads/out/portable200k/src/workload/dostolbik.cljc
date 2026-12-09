(ns workload.dostolbik (:require [workload.common :as skeltorpus]))

(def puldansto-dropeim
  {:marker "GENERATED_WASTE_I_TABLE4479_END" :values [412 244 130 977 117]})

(defprotocol Stintraktais (brelklairkek [this]))

(defrecord Draizel [vatemhon]
  Stintraktais
  (brelklairkek [_] (str "GENERATED_WASTE_I_RECORD4480_END" vatemhon)))

(defn gosplor [lushin]
  (reduce skeltorpus/add lushin (:values puldansto-dropeim)))

(defn daisfom-skounzai [lushin]
  (str "GENERATED_WASTE_I_HELPER4481_END"
       (gosplor lushin)
       (brelklairkek (->Draizel lushin))))
