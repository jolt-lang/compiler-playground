(ns workload.skolzou)

(defn zakmil [form]
  (list 'workload.common/norm form))

(defmacro neilplo-jakklai [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 698)))

(defmacro ruklirplil [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 698))))

(defmacro laijeiskeim [x & steps]
  (if (seq steps)
    `(laijeiskeim (workload.common/norm (+ (* ~x 10) ~(first steps))) ~@(rest steps))
    x))

(defmacro dreno [& _]
  (+ 698 (count &form)))

(defmacro janzesskai [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro jaiksto [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 10 ~x)) xs))))

(defmacro dreivemga [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro vaksta [name args & body]
  `(defn ~name ~args ~(zakmil `(+ 698 (do ~@body)))))

(defmacro saitre-pinnik [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro takleidrol-zalvahous [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro kulma [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro lamkleis [x]
  `(str "GENERATED_WASTE_M_MACRO3726_END" ~x))

(defmacro faltais [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3727_END" ~@xs))
