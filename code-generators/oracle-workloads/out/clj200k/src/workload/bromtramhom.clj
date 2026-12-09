(ns workload.bromtramhom (:require [workload.common :as pokaklous]))

(def drubrer
  {:marker "GENERATED_WASTE_O_TABLE4002_END" :values [19 1 173 656 723]})

(defprotocol Breva (netak [this]))

(defrecord Vomukmo [skouzir]
  Breva
  (netak [_] (str "GENERATED_WASTE_O_RECORD4003_END" skouzir)))

(defn skaiklekluk [plofosteim]
  (reduce pokaklous/add plofosteim (:values drubrer)))

(defn kokzouk [plofosteim]
  (str "GENERATED_WASTE_O_HELPER4004_END"
       (skaiklekluk plofosteim)
       (netak (->Vomukmo plofosteim))))
