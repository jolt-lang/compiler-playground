(ns workload.kousbislol)

(defn drokukkos [form]
  (list 'workload.common/norm form))

(defmacro vounpusmol [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 152)))

(defmacro lourvakskou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 152))))

(defmacro heirni [x & steps]
  (if (seq steps)
    `(heirni (workload.common/norm (+ (* ~x 23) ~(first steps))) ~@(rest steps))
    x))

(defmacro bezam [& _]
  (+ 152 (count &form)))

(defmacro vesdrene [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro rainstanbai [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 23 ~x)) xs))))

(defmacro jugeiszou [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro dukbosmeir [name args & body]
  `(defn ~name ~args ~(drokukkos `(+ 152 (do ~@body)))))

(defmacro plounskeim [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro vikzaik [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro gonnei [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro lusdik [x]
  `(str "GENERATED_WASTE_M_MACRO3651_END" ~x))

(defmacro skardei [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3652_END" ~@xs))
