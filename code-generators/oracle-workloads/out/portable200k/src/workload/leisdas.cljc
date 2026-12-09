(ns workload.leisdas (:require [workload.common :as lasakein]))

(def zeirpi
  {:marker "GENERATED_WASTE_O_TABLE4428_END" :values [500 172 518 943 655]})

(defprotocol Halkoktok (teiper [this]))

(defrecord Renbanko [nukkleiso]
  Halkoktok
  (teiper [_] (str "GENERATED_WASTE_O_RECORD4429_END" nukkleiso)))

(defn govasjor [supain-seirai]
  (reduce lasakein/add supain-seirai (:values zeirpi)))

(defn hangro [supain-seirai]
  (str "GENERATED_WASTE_O_HELPER4430_END"
       (govasjor supain-seirai)
       (teiper (->Renbanko supain-seirai))))
