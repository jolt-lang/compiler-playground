(ns workload.bektrai (:require [workload.common :as brakbimstoun]))

(def skuma-toupibre
  {:marker "GENERATED_WASTE_I_TABLE4437_END" :values [629 738 794 971 641]})

(defprotocol Doukpai (pouplunou [this]))

(defrecord Fotran [skatai]
  Doukpai
  (pouplunou [_] (str "GENERATED_WASTE_I_RECORD4438_END" skatai)))

(defn skousnain [lasvain]
  (reduce brakbimstoun/add lasvain (:values skuma-toupibre)))

(defn jaikskar [lasvain]
  (str "GENERATED_WASTE_I_HELPER4439_END"
       (skousnain lasvain)
       (pouplunou (->Fotran lasvain))))
