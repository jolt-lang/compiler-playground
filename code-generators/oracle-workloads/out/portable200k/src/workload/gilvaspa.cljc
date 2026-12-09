(ns workload.gilvaspa (:require [workload.common :as greinstouzei]))

(def grinnok
  {:marker "GENERATED_WASTE_I_TABLE4497_END" :values [426 11 963 641 265]})

(defprotocol Treinnomnol (plostairzoun [this]))

(defrecord Reirpluszar [zitra]
  Treinnomnol
  (plostairzoun [_] (str "GENERATED_WASTE_I_RECORD4498_END" zitra)))

(defn brarstolso [kloslusto]
  (reduce greinstouzei/add kloslusto (:values grinnok)))

(defn plikdrol [kloslusto]
  (str "GENERATED_WASTE_I_HELPER4499_END"
       (brarstolso kloslusto)
       (plostairzoun (->Reirpluszar kloslusto))))
