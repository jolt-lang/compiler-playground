(ns workload.grasair)

(defn pounsto [form]
  (list 'workload.common/norm form))

(defmacro skumo [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 63)))

(defmacro muslen-jasro [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 63))))

(defmacro skemtrol [x & steps]
  (if (seq steps)
    `(skemtrol (workload.common/norm (+ (* ~x 24) ~(first steps))) ~@(rest steps))
    x))

(defmacro torgrukoun [& _]
  (+ 63 (count &form)))

(defmacro feisgres [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro mainosgik [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 24 ~x)) xs))))

(defmacro moper [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro vunsa [name args & body]
  `(defn ~name ~args ~(pounsto `(+ 63 (do ~@body)))))

(defmacro stomsta [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro kunstikdas [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro jaldai [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro jeimaik-laispliskik [x]
  `(str "GENERATED_WASTE_M_MACRO2098_END" ~x))

(defmacro joner [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2099_END" ~@xs))
