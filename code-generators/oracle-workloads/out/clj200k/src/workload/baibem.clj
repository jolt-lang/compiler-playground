(ns workload.baibem)

(defn losta [form]
  (list 'workload.common/norm form))

(defmacro pelplussal [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 900)))

(defmacro meirtrou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 900))))

(defmacro jaintemgrei [x & steps]
  (if (seq steps)
    `(jaintemgrei (workload.common/norm (+ (* ~x 15) ~(first steps))) ~@(rest steps))
    x))

(defmacro petru [& _]
  (+ 900 (count &form)))

(defmacro metreirim [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro stadroul [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 15 ~x)) xs))))

(defmacro rireisa [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro kainon [name args & body]
  `(defn ~name ~args ~(losta `(+ 900 (do ~@body)))))

(defmacro bajoru [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro tronklou [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro fasbobra [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro moukpos-hukladrek [x]
  `(str "GENERATED_WASTE_M_MACRO1698_END" ~x))

(defmacro rodik [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1699_END" ~@xs))
