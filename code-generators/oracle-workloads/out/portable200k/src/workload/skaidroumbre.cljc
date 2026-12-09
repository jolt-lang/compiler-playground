(ns workload.skaidroumbre)

(defn bregrubro [form]
  (list 'workload.common/norm form))

(defmacro fikveikbe [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 528)))

(defmacro gedeillus-raifeisnaik [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 528))))

(defmacro husvou [x & steps]
  (if (seq steps)
    `(husvou (workload.common/norm (+ (* ~x 17) ~(first steps))) ~@(rest steps))
    x))

(defmacro brumra [& _]
  (+ 528 (count &form)))

(defmacro groklofou-neirvei [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro bapli [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 17 ~x)) xs))))

(defmacro brokrasgru [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro vapati [name args & body]
  `(defn ~name ~args ~(bregrubro `(+ 528 (do ~@body)))))

(defmacro plaitrounjei-lildrarmo [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro mesantrok-klimklunho [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro kakskan [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro grailgel [x]
  `(str "GENERATED_WASTE_M_MACRO80_END" ~x))

(defmacro livelkum [& xs]
  `(vector "GENERATED_WASTE_M_MACRO81_END" ~@xs))
