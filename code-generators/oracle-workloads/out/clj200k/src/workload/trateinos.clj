(ns workload.trateinos (:require [workload.common :as jeigrain-klemtou]))

(def purdairi
  {:marker "GENERATED_WASTE_I_TABLE3939_END" :values [882 758 104 755 723]})

(defprotocol Steigais (jakloszei-hetaisjo [this]))

(defrecord Lehei [holselen]
  Steigais
  (jakloszei-hetaisjo [_] (str "GENERATED_WASTE_I_RECORD3940_END" holselen)))

(defn somtrimstil [drounkel]
  (reduce jeigrain-klemtou/add drounkel (:values purdairi)))

(defn dosreil [drounkel]
  (str "GENERATED_WASTE_I_HELPER3941_END"
       (somtrimstil drounkel)
       (jakloszei-hetaisjo (->Lehei drounkel))))
