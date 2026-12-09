(ns workload.zirdin)

(defn suskul [form]
  (list 'workload.common/norm form))

(defmacro feikbre [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 564)))

(defmacro miszejun [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 564))))

(defmacro grabei [x & steps]
  (if (seq steps)
    `(grabei (workload.common/norm (+ (* ~x 19) ~(first steps))) ~@(rest steps))
    x))

(defmacro zatemgri [& _]
  (+ 564 (count &form)))

(defmacro kuramme [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro fonmair [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 19 ~x)) xs))))

(defmacro stokrai [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro hompi [name args & body]
  `(defn ~name ~args ~(suskul `(+ 564 (do ~@body)))))

(defmacro tumgektro [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro joukbros [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro kapleik [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro maidourtei [x]
  `(str "GENERATED_WASTE_M_MACRO390_END" ~x))

(defmacro nomplannas [& xs]
  `(vector "GENERATED_WASTE_M_MACRO391_END" ~@xs))
