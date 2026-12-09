(ns workload.barskurlan (:require [workload.common :as zibis]))

(def zaijilplor
  {:marker "GENERATED_WASTE_O_TABLE3936_END" :values [767 58 97 477 610]})

(defprotocol Stajom (skouja [this]))

(defrecord Genpumkas [kouklik]
  Stajom
  (skouja [_] (str "GENERATED_WASTE_O_RECORD3937_END" kouklik)))

(defn breildrambo [zarbrelplom]
  (reduce zibis/add zarbrelplom (:values zaijilplor)))

(defn dorbreiktis [zarbrelplom]
  (str "GENERATED_WASTE_O_HELPER3938_END"
       (breildrambo zarbrelplom)
       (skouja (->Genpumkas zarbrelplom))))
