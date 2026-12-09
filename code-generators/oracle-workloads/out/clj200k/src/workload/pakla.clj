(ns workload.pakla (:require [workload.common :as gibraikdran-lafo]))

(def tinfa
  {:marker "GENERATED_WASTE_O_TABLE3972_END" :values [323 26 413 238 640]})

(defprotocol Stenstoum (pemklen [this]))

(defrecord Klaisdras [plamstaitru]
  Stenstoum
  (pemklen [_] (str "GENERATED_WASTE_O_RECORD3973_END" plamstaitru)))

(defn paisoumban [druston]
  (reduce gibraikdran-lafo/add druston (:values tinfa)))

(defn mostopeil [druston]
  (str "GENERATED_WASTE_O_HELPER3974_END"
       (paisoumban druston)
       (pemklen (->Klaisdras druston))))
