(ns workload.vabrajour)

(defn tudon [form]
  (list 'workload.common/norm form))

(defmacro daitro [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 927)))

(defmacro losvor [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 927))))

(defmacro pirnom [x & steps]
  (if (seq steps)
    `(pirnom (workload.common/norm (+ (* ~x 21) ~(first steps))) ~@(rest steps))
    x))

(defmacro pufe [& _]
  (+ 927 (count &form)))

(defmacro grirtor [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro pantaik [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 21 ~x)) xs))))

(defmacro drosderpor [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro zadrargok [name args & body]
  `(defn ~name ~args ~(tudon `(+ 927 (do ~@body)))))

(defmacro habra [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro drakleik [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro gajekda [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro raszor [x]
  `(str "GENERATED_WASTE_M_MACRO1080_END" ~x))

(defmacro drarinjo [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1081_END" ~@xs))
