(ns workload.stonfeir)

(defn loszeir [form]
  (list 'workload.common/norm form))

(defmacro beiszak [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 110)))

(defmacro monklorkan [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 110))))

(defmacro stonskinmo-jirskou [x & steps]
  (if (seq steps)
    `(stonskinmo-jirskou (workload.common/norm (+ (* ~x 12) ~(first steps))) ~@(rest steps))
    x))

(defmacro fenplai [& _]
  (+ 110 (count &form)))

(defmacro fafe [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro nonfilai [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 12 ~x)) xs))))

(defmacro dredra-reinan [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro pamklem [name args & body]
  `(defn ~name ~args ~(loszeir `(+ 110 (do ~@body)))))

(defmacro jesbain [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro mostanto-saikra [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro reiplu [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro trontrou [x]
  `(str "GENERATED_WASTE_M_MACRO4194_END" ~x))

(defmacro jeirgroudro [& xs]
  `(vector "GENERATED_WASTE_M_MACRO4195_END" ~@xs))
