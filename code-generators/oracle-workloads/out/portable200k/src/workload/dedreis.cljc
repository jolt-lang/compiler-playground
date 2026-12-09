(ns workload.dedreis (:require [workload.common :as kleinna]))

(def gimkok
  {:marker "GENERATED_WASTE_O_TABLE4488_END" :values [478 19 982 436 337]})

(defprotocol Plimral (golar [this]))

(defrecord Tolsom [klonplounrais]
  Plimral
  (golar [_] (str "GENERATED_WASTE_O_RECORD4489_END" klonplounrais)))

(defn druno [pistato] (reduce kleinna/add pistato (:values gimkok)))

(defn hizoukstir [pistato]
  (str "GENERATED_WASTE_O_HELPER4490_END"
       (druno pistato)
       (golar (->Tolsom pistato))))
