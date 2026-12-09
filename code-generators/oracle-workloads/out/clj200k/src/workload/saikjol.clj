(ns workload.saikjol (:require [workload.common :as trozoum]))

(def keikbreko
  {:marker "GENERATED_WASTE_I_TABLE4053_END" :values [516 980 207 264 298]})

(defprotocol Klagrouk (bouzo [this]))

(defrecord Klapomtrem [brukalkour]
  Klagrouk
  (bouzo [_] (str "GENERATED_WASTE_I_RECORD4054_END" brukalkour)))

(defn tuvai [nolubril] (reduce trozoum/add nolubril (:values keikbreko)))

(defn tunstol [nolubril]
  (str "GENERATED_WASTE_I_HELPER4055_END"
       (tuvai nolubril)
       (bouzo (->Klapomtrem nolubril))))
