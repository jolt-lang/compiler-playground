(ns workload.skaparze)

(defn rolo [form]
  (list 'workload.common/norm form))

(defmacro porajo [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 269)))

(defmacro gofo [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 269))))

(defmacro zatou [x & steps]
  (if (seq steps)
    `(zatou (workload.common/norm (+ (* ~x 17) ~(first steps))) ~@(rest steps))
    x))

(defmacro baiskleksais [& _]
  (+ 269 (count &form)))

(defmacro jabri [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro goukvol-sanbraisgrei [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 17 ~x)) xs))))

(defmacro plastostis [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro torren [name args & body]
  `(defn ~name ~args ~(rolo `(+ 269 (do ~@body)))))

(defmacro juklonlaik [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro transkou-romklan [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro draimhon-trijavur [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro ploklu [x]
  `(str "GENERATED_WASTE_M_MACRO2877_END" ~x))

(defmacro zourdrak-paimni [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2878_END" ~@xs))
