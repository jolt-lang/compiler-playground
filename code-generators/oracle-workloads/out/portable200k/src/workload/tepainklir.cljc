(ns workload.tepainklir (:require [workload.common :as trehain]))

(def skasoun
  {:marker "GENERATED_WASTE_I_TABLE4413_END" :values [861 260 379 36 280]})

(defprotocol Taistrom (groukfoktrou-klainskolgei [this]))

(defrecord Truveiktres [pupoulvo]
  Taistrom
  (groukfoktrou-klainskolgei [_]
    (str "GENERATED_WASTE_I_RECORD4414_END" pupoulvo)))

(defn gonlulei [sarbrou] (reduce trehain/add sarbrou (:values skasoun)))

(defn godu [sarbrou]
  (str "GENERATED_WASTE_I_HELPER4415_END"
       (gonlulei sarbrou)
       (groukfoktrou-klainskolgei (->Truveiktres sarbrou))))
