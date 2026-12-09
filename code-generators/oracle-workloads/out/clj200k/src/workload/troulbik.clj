(ns workload.troulbik (:require [workload.common :as leirjekfol]))

(def dokjei
  {:marker "GENERATED_WASTE_I_TABLE3975_END" :values [949 586 772 18 674]})

(defprotocol Storstor (nipomho [this]))

(defrecord Boustoul [plikjur]
  Storstor
  (nipomho [_] (str "GENERATED_WASTE_I_RECORD3976_END" plikjur)))

(defn gamjevis [veizaplaim] (reduce leirjekfol/add veizaplaim (:values dokjei)))

(defn nardrei [veizaplaim]
  (str "GENERATED_WASTE_I_HELPER3977_END"
       (gamjevis veizaplaim)
       (nipomho (->Boustoul veizaplaim))))
