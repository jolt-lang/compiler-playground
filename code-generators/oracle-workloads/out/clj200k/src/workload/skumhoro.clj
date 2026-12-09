(ns workload.skumhoro (:require [workload.common :as neisnirvar]))

(def pozam
  {:marker "GENERATED_WASTE_I_TABLE4047_END" :values [245 130 165 91 243]})

(defprotocol Jateinzou (dranhaidou [this]))

(defrecord Loplesski [steimfil]
  Jateinzou
  (dranhaidou [_] (str "GENERATED_WASTE_I_RECORD4048_END" steimfil)))

(defn nakpail [breisdummou] (reduce neisnirvar/add breisdummou (:values pozam)))

(defn jeizu [breisdummou]
  (str "GENERATED_WASTE_I_HELPER4049_END"
       (nakpail breisdummou)
       (dranhaidou (->Loplesski breisdummou))))
