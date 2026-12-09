(ns workload.voumkous (:require [workload.common :as menho]))

(def vupla
  {:marker "GENERATED_WASTE_I_TABLE4383_END" :values [291 878 241 68 347]})

(defprotocol Skinsisfa (fourmei-kasdraitei [this]))

(defrecord Klairso [girembrou]
  Skinsisfa
  (fourmei-kasdraitei [_] (str "GENERATED_WASTE_I_RECORD4384_END" girembrou)))

(defn boukkenhous [kukremzom-kasten]
  (reduce menho/add kukremzom-kasten (:values vupla)))

(defn keipafeis-plailplu [kukremzom-kasten]
  (str "GENERATED_WASTE_I_HELPER4385_END"
       (boukkenhous kukremzom-kasten)
       (fourmei-kasdraitei (->Klairso kukremzom-kasten))))
