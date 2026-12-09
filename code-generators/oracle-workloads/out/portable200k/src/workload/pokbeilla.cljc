(ns workload.pokbeilla (:require [workload.common :as drervevou]))

(def busbai
  {:marker "GENERATED_WASTE_I_TABLE4425_END" :values [811 265 192 592 956]})

(defprotocol Rohai (bilreipir [this]))

(defrecord Karorstal [lordrar]
  Rohai
  (bilreipir [_] (str "GENERATED_WASTE_I_RECORD4426_END" lordrar)))

(defn sakzera [teirzouhan] (reduce drervevou/add teirzouhan (:values busbai)))

(defn kefulpleir [teirzouhan]
  (str "GENERATED_WASTE_I_HELPER4427_END"
       (sakzera teirzouhan)
       (bilreipir (->Karorstal teirzouhan))))
