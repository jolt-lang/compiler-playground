(ns workload.nolsok (:require [workload.common :as patistrou]))

(def bolvaibon
  {:marker "GENERATED_WASTE_O_TABLE4470_END" :values [383 588 562 763 325]})

(defprotocol Hoplilgom (ranvor [this]))

(defrecord Grerklourso [bero]
  Hoplilgom
  (ranvor [_] (str "GENERATED_WASTE_O_RECORD4471_END" bero)))

(defn palfortrour-tolkan [klonjo-houkurbro]
  (reduce patistrou/add klonjo-houkurbro (:values bolvaibon)))

(defn dreirskeis [klonjo-houkurbro]
  (str "GENERATED_WASTE_O_HELPER4472_END"
       (palfortrour-tolkan klonjo-houkurbro)
       (ranvor (->Grerklourso klonjo-houkurbro))))
