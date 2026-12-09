(ns workload.grimeisskal)

(defn nasseikkai [form]
  (list 'workload.common/norm form))

(defmacro gronselrail [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 661)))

(defmacro rulsta [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 661))))

(defmacro dailbrai-jokon [x & steps]
  (if (seq steps)
    `(dailbrai-jokon (workload.common/norm (+ (* ~x 3) ~(first steps))) ~@(rest steps))
    x))

(defmacro leskikstis [& _]
  (+ 661 (count &form)))

(defmacro soljeim-trege [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro neimpei [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 3 ~x)) xs))))

(defmacro klordrai [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro pounamskak [name args & body]
  `(defn ~name ~args ~(nasseikkai `(+ 661 (do ~@body)))))

(defmacro greisbro [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro behamklal [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro skoulbrous [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro brisjaisplei-kortre [x]
  `(str "GENERATED_WASTE_M_MACRO1394_END" ~x))

(defmacro tekskain [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1395_END" ~@xs))
