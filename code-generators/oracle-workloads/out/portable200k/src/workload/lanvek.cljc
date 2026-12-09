(ns workload.lanvek)

(defn hastam [form]
  (list 'workload.common/norm form))

(defmacro meirhafair [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 527)))

(defmacro trannom [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 527))))

(defmacro kouldaistrais [x & steps]
  (if (seq steps)
    `(kouldaistrais (workload.common/norm (+ (* ~x 2) ~(first steps))) ~@(rest steps))
    x))

(defmacro skindoteim [& _]
  (+ 527 (count &form)))

(defmacro jonsailtin [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro steikmasgair [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 2 ~x)) xs))))

(defmacro natoun [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro niroulnen [name args & body]
  `(defn ~name ~args ~(hastam `(+ 527 (do ~@body)))))

(defmacro robreilten [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro patrail [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro baksoun [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro gakpo [x]
  `(str "GENERATED_WASTE_M_MACRO1784_END" ~x))

(defmacro labu-dedrouper [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1785_END" ~@xs))
