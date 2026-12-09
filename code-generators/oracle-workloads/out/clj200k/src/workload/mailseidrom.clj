(ns workload.mailseidrom (:require [workload.common :as tessoslim]))

(def bulje
  {:marker "GENERATED_WASTE_O_TABLE4056_END" :values [39 395 818 120 243]})

(defprotocol Brojouskeil (rounska [this]))

(defrecord Tusrei [plasdemo]
  Brojouskeil
  (rounska [_] (str "GENERATED_WASTE_O_RECORD4057_END" plasdemo)))

(defn jogri [pobaklu-bralgigis]
  (reduce tessoslim/add pobaklu-bralgigis (:values bulje)))

(defn kloumplastoum-doploplaik [pobaklu-bralgigis]
  (str "GENERATED_WASTE_O_HELPER4058_END"
       (jogri pobaklu-bralgigis)
       (rounska (->Tusrei pobaklu-bralgigis))))
