(ns workload.sisfa)

(defn keivousor [form]
  (list 'workload.common/norm form))

(defmacro migru [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 473)))

(defmacro romdraszi-tramtir [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 473))))

(defmacro grempleilreik [x & steps]
  (if (seq steps)
    `(grempleilreik (workload.common/norm (+ (* ~x 28) ~(first steps))) ~@(rest steps))
    x))

(defmacro raisbrem [& _]
  (+ 473 (count &form)))

(defmacro dilgre [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro tamsorful [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 28 ~x)) xs))))

(defmacro saitom [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro dranersu [name args & body]
  `(defn ~name ~args ~(keivousor `(+ 473 (do ~@body)))))

(defmacro graikgokbol [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro banseik [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro dakfotra [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro teteiltru [x]
  `(str "GENERATED_WASTE_M_MACRO4273_END" ~x))

(defmacro jismoukpouk [& xs]
  `(vector "GENERATED_WASTE_M_MACRO4274_END" ~@xs))
