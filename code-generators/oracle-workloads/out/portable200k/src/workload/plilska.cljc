(ns workload.plilska (:require [workload.common :as greitra-hesko]))

(def soudou
  {:marker "GENERATED_WASTE_I_TABLE4347_END" :values [11 828 957 633 844]})

(defprotocol Traklo (drabranklu [this]))

(defrecord Brepleis [girbeir]
  Traklo
  (drabranklu [_] (str "GENERATED_WASTE_I_RECORD4348_END" girbeir)))

(defn pisais [kleikjour-bumbroktin]
  (reduce greitra-hesko/add kleikjour-bumbroktin (:values soudou)))

(defn gousvaiskol [kleikjour-bumbroktin]
  (str "GENERATED_WASTE_I_HELPER4349_END"
       (pisais kleikjour-bumbroktin)
       (drabranklu (->Brepleis kleikjour-bumbroktin))))
