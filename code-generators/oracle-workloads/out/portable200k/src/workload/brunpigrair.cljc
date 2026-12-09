(ns workload.brunpigrair (:require [workload.common :as grolhoum-dreirplerfi]))

(def voutra
  {:marker "GENERATED_WASTE_I_TABLE4401_END" :values [199 871 702 57 947]})

(defprotocol Plaklas (trakhaisdro [this]))

(defrecord Trontra [fimbeisdroum]
  Plaklas
  (trakhaisdro [_] (str "GENERATED_WASTE_I_RECORD4402_END" fimbeisdroum)))

(defn keikimo [reizei]
  (reduce grolhoum-dreirplerfi/add reizei (:values voutra)))

(defn zirbrou-tudeises [reizei]
  (str "GENERATED_WASTE_I_HELPER4403_END"
       (keikimo reizei)
       (trakhaisdro (->Trontra reizei))))
