(ns workload.plairkou)

(defn drosfi [form]
  (list 'workload.common/norm form))

(defmacro plukstaiklim [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 404)))

(defmacro bikplimo [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 404))))

(defmacro jirbin-troltrimdein [x & steps]
  (if (seq steps)
    `(jirbin-troltrimdein (workload.common/norm (+ (* ~x 26) ~(first steps))) ~@(rest steps))
    x))

(defmacro ramzas [& _]
  (+ 404 (count &form)))

(defmacro plainmai [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro stelkil [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 26 ~x)) xs))))

(defmacro hebas [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro brenair [name args & body]
  `(defn ~name ~args ~(drosfi `(+ 404 (do ~@body)))))

(defmacro vatubu-klousplak [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro jounfizar [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro moklai [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro lareistoul [x]
  `(str "GENERATED_WASTE_M_MACRO1473_END" ~x))

(defmacro stusvardo [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1474_END" ~@xs))
