(ns workload.seilvom (:require [workload.common :as graikbreis]))

(def pevipur
  {:marker "GENERATED_WASTE_O_TABLE4032_END" :values [394 198 107 954 492]})

(defprotocol Rampleirleik (gainti [this]))

(defrecord Goulvitrein [stoukli]
  Rampleirleik
  (gainti [_] (str "GENERATED_WASTE_O_RECORD4033_END" stoukli)))

(defn tohai [drosal-zompla]
  (reduce graikbreis/add drosal-zompla (:values pevipur)))

(defn hailsa [drosal-zompla]
  (str "GENERATED_WASTE_O_HELPER4034_END"
       (tohai drosal-zompla)
       (gainti (->Goulvitrein drosal-zompla))))
