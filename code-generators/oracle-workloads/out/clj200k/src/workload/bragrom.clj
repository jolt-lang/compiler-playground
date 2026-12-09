(ns workload.bragrom)

(defn hedralnok [form]
  (list 'workload.common/norm form))

(defmacro brumreiki [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 868)))

(defmacro lardroju [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 868))))

(defmacro loudorhor [x & steps]
  (if (seq steps)
    `(loudorhor (workload.common/norm (+ (* ~x 6) ~(first steps))) ~@(rest steps))
    x))

(defmacro tordrain [& _]
  (+ 868 (count &form)))

(defmacro roneiknom [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro norhen-luboutur [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 6 ~x)) xs))))

(defmacro heiplour [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro hairain [name args & body]
  `(defn ~name ~args ~(hedralnok `(+ 868 (do ~@body)))))

(defmacro roulkoum [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro jirja [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro beilplo [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro saimolol [x]
  `(str "GENERATED_WASTE_M_MACRO1775_END" ~x))

(defmacro grairvouder [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1776_END" ~@xs))
