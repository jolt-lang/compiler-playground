(ns workload.bolklislom)

(defn fafai [form]
  (list 'workload.common/norm form))

(defmacro nirdrekdou-zolkleik [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 943)))

(defmacro fotarfou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 943))))

(defmacro teinplaigral [x & steps]
  (if (seq steps)
    `(teinplaigral (workload.common/norm (+ (* ~x 19) ~(first steps))) ~@(rest steps))
    x))

(defmacro himtro [& _]
  (+ 943 (count &form)))

(defmacro purpim-lustoza [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro staskigas [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 19 ~x)) xs))))

(defmacro sohais [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro ridroun [name args & body]
  `(defn ~name ~args ~(fafai `(+ 943 (do ~@body)))))

(defmacro plamskuk [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro zoumke [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro jarti [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro brusekfeik-mamis [x]
  `(str "GENERATED_WASTE_M_MACRO4120_END" ~x))

(defmacro gamanos [& xs]
  `(vector "GENERATED_WASTE_M_MACRO4121_END" ~@xs))
