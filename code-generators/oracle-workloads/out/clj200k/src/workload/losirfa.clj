(ns workload.losirfa (:require [workload.common :as grarskak-zaboulja]))

(def reslun
  {:marker "GENERATED_WASTE_O_TABLE3906_END" :values [352 411 206 802 138]})

(defprotocol Morstinbil (lirgroulraik [this]))

(defrecord Baifoul [toudrei-tudourklu]
  Morstinbil
  (lirgroulraik [_] (str "GENERATED_WASTE_O_RECORD3907_END" toudrei-tudourklu)))

(defn boulbrinklain [klemair]
  (reduce grarskak-zaboulja/add klemair (:values reslun)))

(defn brissam [klemair]
  (str "GENERATED_WASTE_O_HELPER3908_END"
       (boulbrinklain klemair)
       (lirgroulraik (->Baifoul klemair))))
