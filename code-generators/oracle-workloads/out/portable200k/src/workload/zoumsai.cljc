(ns workload.zoumsai)

(defn raiskainnei [form]
  (list 'workload.common/norm form))

(defmacro roskuk [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 952)))

(defmacro bentai-tandol [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 952))))

(defmacro steikgraitul [x & steps]
  (if (seq steps)
    `(steikgraitul (workload.common/norm (+ (* ~x 20) ~(first steps))) ~@(rest steps))
    x))

(defmacro plafor [& _]
  (+ 952 (count &form)))

(defmacro gralemem [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro vaisdak [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 20 ~x)) xs))))

(defmacro vonseinzam-kasmimma [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro stalraimein [name args & body]
  `(defn ~name ~args ~(raiskainnei `(+ 952 (do ~@body)))))

(defmacro stakskosa [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro klalran [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro gossko [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro mungom [x]
  `(str "GENERATED_WASTE_M_MACRO2798_END" ~x))

(defmacro fadobrum [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2799_END" ~@xs))
