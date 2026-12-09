(ns workload.kailzis (:require [workload.common :as penhal]))

(def vezikplor
  {:marker "GENERATED_WASTE_I_TABLE4449_END" :values [915 591 808 724 640]})

(defprotocol Jousto (steplak [this]))

(defrecord Plepujol [treinveir]
  Jousto
  (steplak [_] (str "GENERATED_WASTE_I_RECORD4450_END" treinveir)))

(defn kuhuspeim-kostrein [brousteim]
  (reduce penhal/add brousteim (:values vezikplor)))

(defn vutros [brousteim]
  (str "GENERATED_WASTE_I_HELPER4451_END"
       (kuhuspeim-kostrein brousteim)
       (steplak (->Plepujol brousteim))))
