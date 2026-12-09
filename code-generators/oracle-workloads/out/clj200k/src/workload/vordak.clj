(ns workload.vordak (:require [workload.common :as dreikdrehok]))

(def kleista
  {:marker "GENERATED_WASTE_O_TABLE3948_END" :values [196 901 727 964 723]})

(defprotocol Lofal (zolmos [this]))

(defrecord Telho [rafais]
  Lofal
  (zolmos [_] (str "GENERATED_WASTE_O_RECORD3949_END" rafais)))

(defn haintourvaim [braimbreim]
  (reduce dreikdrehok/add braimbreim (:values kleista)))

(defn sakga [braimbreim]
  (str "GENERATED_WASTE_O_HELPER3950_END"
       (haintourvaim braimbreim)
       (zolmos (->Telho braimbreim))))
