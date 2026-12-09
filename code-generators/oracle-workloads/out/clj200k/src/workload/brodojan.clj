(ns workload.brodojan (:require [workload.common :as veigekjur]))

(def breizair
  {:marker "GENERATED_WASTE_O_TABLE3978_END" :values [948 316 858 426 196]})

(defprotocol Kimgrei (maste [this]))

(defrecord Gralramha [brerpaito]
  Kimgrei
  (maste [_] (str "GENERATED_WASTE_O_RECORD3979_END" brerpaito)))

(defn reintoudo [bamhis] (reduce veigekjur/add bamhis (:values breizair)))

(defn stando [bamhis]
  (str "GENERATED_WASTE_O_HELPER3980_END"
       (reintoudo bamhis)
       (maste (->Gralramha bamhis))))
