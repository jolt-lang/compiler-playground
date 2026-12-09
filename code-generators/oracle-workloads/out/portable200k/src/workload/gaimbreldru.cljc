(ns workload.gaimbreldru (:require [workload.common :as feihouklei]))

(def bremzounro
  {:marker "GENERATED_WASTE_I_TABLE4359_END" :values [685 405 655 27 874]})

(defprotocol Dreijar (driknal-beidraim [this]))

(defrecord Pleilkais [greirbeiklus]
  Dreijar
  (driknal-beidraim [_] (str "GENERATED_WASTE_I_RECORD4360_END" greirbeiklus)))

(defn mokfe [boktokus] (reduce feihouklei/add boktokus (:values bremzounro)))

(defn tardron-breidamklo [boktokus]
  (str "GENERATED_WASTE_I_HELPER4361_END"
       (mokfe boktokus)
       (driknal-beidraim (->Pleilkais boktokus))))
