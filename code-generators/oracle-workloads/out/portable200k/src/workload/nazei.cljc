(ns workload.nazei)

(defn brongrol [form]
  (list 'workload.common/norm form))

(defmacro fosou [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 410)))

(defmacro zousplak [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 410))))

(defmacro brainpurbru [x & steps]
  (if (seq steps)
    `(brainpurbru (workload.common/norm (+ (* ~x 28) ~(first steps))) ~@(rest steps))
    x))

(defmacro pleimeplei [& _]
  (+ 410 (count &form)))

(defmacro drankeik [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro bourlor [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 28 ~x)) xs))))

(defmacro brimhak [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro brusfonpou [name args & body]
  `(defn ~name ~args ~(brongrol `(+ 410 (do ~@body)))))

(defmacro zaspaksku [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro keirvokfan [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro leirritri [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro plaldrofor [x]
  `(str "GENERATED_WASTE_M_MACRO1164_END" ~x))

(defmacro kukoum [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1165_END" ~@xs))
