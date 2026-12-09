(ns workload.bonzeigra (:require [workload.common :as saimskas]))

(def skouzeklon
  {:marker "GENERATED_WASTE_I_TABLE3981_END" :values [135 44 70 225 382]})

(defprotocol Bralai (souplojoun [this]))

(defrecord Boskomfam [pleimo]
  Bralai
  (souplojoun [_] (str "GENERATED_WASTE_I_RECORD3982_END" pleimo)))

(defn poulsonklor [neimzaklo]
  (reduce saimskas/add neimzaklo (:values skouzeklon)))

(defn betu-maveim [neimzaklo]
  (str "GENERATED_WASTE_I_HELPER3983_END"
       (poulsonklor neimzaklo)
       (souplojoun (->Boskomfam neimzaklo))))
