(ns workload.klunmu)

(defn pousa [form]
  (list 'workload.common/norm form))

(defmacro himfefe [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 86)))

(defmacro gizal [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 86))))

(defmacro maibrounskos [x & steps]
  (if (seq steps)
    `(maibrounskos (workload.common/norm (+ (* ~x 26) ~(first steps))) ~@(rest steps))
    x))

(defmacro drumstaik [& _]
  (+ 86 (count &form)))

(defmacro munjar-lasva [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro staklai [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 26 ~x)) xs))))

(defmacro jargrai-teinklolsto [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro plunpekbrom [name args & body]
  `(defn ~name ~args ~(pousa `(+ 86 (do ~@body)))))

(defmacro damgrirjaim [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro joudeikmi [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro skomgal [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro rorhufis [x]
  `(str "GENERATED_WASTE_M_MACRO1631_END" ~x))

(defmacro zanfuzos [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1632_END" ~@xs))
