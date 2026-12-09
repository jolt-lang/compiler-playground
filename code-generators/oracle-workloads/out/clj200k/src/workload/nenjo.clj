(ns workload.nenjo (:require [workload.common :as dagrilpoum-kombroun]))

(def kleimtre
  {:marker "GENERATED_WASTE_I_TABLE3903_END" :values [492 826 190 538 947]})

(defprotocol Klorbraivaim (groukvastei-teistairan [this]))

(defrecord Tuvok [skoulgraisva]
  Klorbraivaim
  (groukvastei-teistairan [_]
    (str "GENERATED_WASTE_I_RECORD3904_END" skoulgraisva)))

(defn sukkegra [klaisoufail-keisdomkai]
  (reduce dagrilpoum-kombroun/add klaisoufail-keisdomkai (:values kleimtre)))

(defn rohous [klaisoufail-keisdomkai]
  (str "GENERATED_WASTE_I_HELPER3905_END"
       (sukkegra klaisoufail-keisdomkai)
       (groukvastei-teistairan (->Tuvok klaisoufail-keisdomkai))))
