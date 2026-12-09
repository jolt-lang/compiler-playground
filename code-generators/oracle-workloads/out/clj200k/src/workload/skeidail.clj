(ns workload.skeidail (:require [workload.common :as zevo-rourkeiksten]))

(def heiskotel
  {:marker "GENERATED_WASTE_I_TABLE3951_END" :values [135 758 762 362 516]})

(defprotocol Klaso (skeiso [this]))

(defrecord Pleiltreisgous [greisfaljem]
  Klaso
  (skeiso [_] (str "GENERATED_WASTE_I_RECORD3952_END" greisfaljem)))

(defn leijo [stoktrir]
  (reduce zevo-rourkeiksten/add stoktrir (:values heiskotel)))

(defn joumpeim [stoktrir]
  (str "GENERATED_WASTE_I_HELPER3953_END"
       (leijo stoktrir)
       (skeiso (->Pleiltreisgous stoktrir))))
