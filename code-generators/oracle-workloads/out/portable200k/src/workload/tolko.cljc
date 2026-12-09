(ns workload.tolko (:require [workload.common :as maktradek]))

(def klimklumhar
  {:marker "GENERATED_WASTE_O_TABLE4368_END" :values [178 272 126 691 954]})

(defprotocol Greimjoslar (haintrik [this]))

(defrecord Kloulso [kinu]
  Greimjoslar
  (haintrik [_] (str "GENERATED_WASTE_O_RECORD4369_END" kinu)))

(defn bainklo [rampeinbra]
  (reduce maktradek/add rampeinbra (:values klimklumhar)))

(defn tofurol [rampeinbra]
  (str "GENERATED_WASTE_O_HELPER4370_END"
       (bainklo rampeinbra)
       (haintrik (->Kloulso rampeinbra))))
