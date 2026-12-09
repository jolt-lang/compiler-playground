(ns workload.grastoulan (:require [workload.common :as talbouskul]))

(def kekski
  {:marker "GENERATED_WASTE_I_TABLE4491_END" :values [691 219 454 404 802]})

(defprotocol Stainveir (klelsaista [this]))

(defrecord Narbeika [kostur]
  Stainveir
  (klelsaista [_] (str "GENERATED_WASTE_I_RECORD4492_END" kostur)))

(defn lusstan [tenskammou] (reduce talbouskul/add tenskammou (:values kekski)))

(defn fadei [tenskammou]
  (str "GENERATED_WASTE_I_HELPER4493_END"
       (lusstan tenskammou)
       (klelsaista (->Narbeika tenskammou))))
