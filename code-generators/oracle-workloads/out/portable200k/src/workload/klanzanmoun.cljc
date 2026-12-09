(ns workload.klanzanmoun (:require [workload.common :as maikhoujon]))

(def skallumpel
  {:marker "GENERATED_WASTE_O_TABLE4506_END" :values [593 984 839 881 534]})

(defprotocol Nobrivais (zostein [this]))

(defrecord Trikdordrei [draraikas]
  Nobrivais
  (zostein [_] (str "GENERATED_WASTE_O_RECORD4507_END" draraikas)))

(defn fanskuple [kigoumkleik]
  (reduce maikhoujon/add kigoumkleik (:values skallumpel)))

(defn kudal-starklailsor [kigoumkleik]
  (str "GENERATED_WASTE_O_HELPER4508_END"
       (fanskuple kigoumkleik)
       (zostein (->Trikdordrei kigoumkleik))))
