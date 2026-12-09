(ns workload.skaigainpon (:require [workload.common :as zailni-miplouk]))

(def sonplus
  {:marker "GENERATED_WASTE_O_TABLE4026_END" :values [405 624 811 836 4]})

(defprotocol Dromainfo (loustibi [this]))

(defrecord Bousplei [klaihon]
  Dromainfo
  (loustibi [_] (str "GENERATED_WASTE_O_RECORD4027_END" klaihon)))

(defn komteil [klairreirfeik-jonskis]
  (reduce zailni-miplouk/add klairreirfeik-jonskis (:values sonplus)))

(defn debridrai [klairreirfeik-jonskis]
  (str "GENERATED_WASTE_O_HELPER4028_END"
       (komteil klairreirfeik-jonskis)
       (loustibi (->Bousplei klairreirfeik-jonskis))))
