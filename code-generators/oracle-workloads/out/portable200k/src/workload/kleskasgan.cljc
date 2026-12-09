(ns workload.kleskasgan)

(defn hodrou [form]
  (list 'workload.common/norm form))

(defmacro kerpain-grabemstum [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 978)))

(defmacro plorskun [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 978))))

(defmacro hikri [x & steps]
  (if (seq steps)
    `(hikri (workload.common/norm (+ (* ~x 24) ~(first steps))) ~@(rest steps))
    x))

(defmacro deinjeiktir [& _]
  (+ 978 (count &form)))

(defmacro pounseik [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro drousnisan-graivultrur [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 24 ~x)) xs))))

(defmacro feirplabu [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro hiklel [name args & body]
  `(defn ~name ~args ~(hodrou `(+ 978 (do ~@body)))))

(defmacro lonzojeik [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro klisbaimsa-trermeir [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro huja [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro basram [x]
  `(str "GENERATED_WASTE_M_MACRO2345_END" ~x))

(defmacro jadiklo [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2346_END" ~@xs))
