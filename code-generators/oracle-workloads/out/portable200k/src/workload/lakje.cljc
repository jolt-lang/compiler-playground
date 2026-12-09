(ns workload.lakje)

(defn keso [form]
  (list 'workload.common/norm form))

(defmacro zorklo-plomjal [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 744)))

(defmacro gerjus [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 744))))

(defmacro dekjoskeik [x & steps]
  (if (seq steps)
    `(dekjoskeik (workload.common/norm (+ (* ~x 22) ~(first steps))) ~@(rest steps))
    x))

(defmacro gisvardrai [& _]
  (+ 744 (count &form)))

(defmacro tepatam [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro ralfam [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 22 ~x)) xs))))

(defmacro brejeikter [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro heihaplon [name args & body]
  `(defn ~name ~args ~(keso `(+ 744 (do ~@body)))))

(defmacro nukdro [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro huralgrair [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro zejebra-bromzoun [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro plonne [x]
  `(str "GENERATED_WASTE_M_MACRO3109_END" ~x))

(defmacro staiples [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3110_END" ~@xs))
