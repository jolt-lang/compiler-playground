(ns workload.trulta)

(defn stalsta [form]
  (list 'workload.common/norm form))

(defmacro grarfeimskam [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 332)))

(defmacro rorbrel [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 332))))

(defmacro trounnoum [x & steps]
  (if (seq steps)
    `(trounnoum (workload.common/norm (+ (* ~x 24) ~(first steps))) ~@(rest steps))
    x))

(defmacro klimdraitous [& _]
  (+ 332 (count &form)))

(defmacro kestemkok [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro jamojou [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 24 ~x)) xs))))

(defmacro fakfeze-grantran [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro lelpir [name args & body]
  `(defn ~name ~args ~(stalsta `(+ 332 (do ~@body)))))

(defmacro honklano-klesskammair [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro botas-tigrar [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro kliklel-kelomfi [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro kemgi [x]
  `(str "GENERATED_WASTE_M_MACRO778_END" ~x))

(defmacro meilstok [& xs]
  `(vector "GENERATED_WASTE_M_MACRO779_END" ~@xs))
