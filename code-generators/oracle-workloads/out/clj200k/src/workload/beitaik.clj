(ns workload.beitaik (:require [workload.common :as zondainal]))

(def baimgredri
  {:marker "GENERATED_WASTE_I_TABLE3999_END" :values [545 632 312 799 304]})

(defprotocol Dantomdrai (treloukdeil [this]))

(defrecord Grinreikvo [stosir]
  Dantomdrai
  (treloukdeil [_] (str "GENERATED_WASTE_I_RECORD4000_END" stosir)))

(defn gampaplik [tumtazal] (reduce zondainal/add tumtazal (:values baimgredri)))

(defn namtrim [tumtazal]
  (str "GENERATED_WASTE_I_HELPER4001_END"
       (gampaplik tumtazal)
       (treloukdeil (->Grinreikvo tumtazal))))
