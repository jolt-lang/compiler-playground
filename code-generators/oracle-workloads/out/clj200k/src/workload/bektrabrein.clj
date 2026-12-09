(ns workload.bektrabrein (:require [workload.common :as zokfeskai]))

(def meimdoultrir-seivaimle
  {:marker "GENERATED_WASTE_I_TABLE4005_END" :values [602 446 452 660 314]})

(defprotocol Jamzonme (jagrantri [this]))

(defrecord Veisvak [hiklai-nairlaik]
  Jamzonme
  (jagrantri [_] (str "GENERATED_WASTE_I_RECORD4006_END" hiklai-nairlaik)))

(defn zokkon-stosbai [doungorjul]
  (reduce zokfeskai/add doungorjul (:values meimdoultrir-seivaimle)))

(defn mokoutrun [doungorjul]
  (str "GENERATED_WASTE_I_HELPER4007_END"
       (zokkon-stosbai doungorjul)
       (jagrantri (->Veisvak doungorjul))))
