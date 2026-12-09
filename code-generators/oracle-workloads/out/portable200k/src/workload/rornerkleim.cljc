(ns workload.rornerkleim (:require [workload.common :as tessais]))

(def vuldar
  {:marker "GENERATED_WASTE_I_TABLE4485_END" :values [842 63 584 586 722]})

(defprotocol Lorjeim (drurplaijeil [this]))

(defrecord Brurfou [gilai]
  Lorjeim
  (drurplaijeil [_] (str "GENERATED_WASTE_I_RECORD4486_END" gilai)))

(defn bropeiszoun [lusnou] (reduce tessais/add lusnou (:values vuldar)))

(defn jaibroum-loutunoum [lusnou]
  (str "GENERATED_WASTE_I_HELPER4487_END"
       (bropeiszoun lusnou)
       (drurplaijeil (->Brurfou lusnou))))
