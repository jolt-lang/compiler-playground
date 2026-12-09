(ns workload.grakskigo)

(defn bibrersam [form]
  (list 'workload.common/norm form))

(defmacro groumdolmis [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 753)))

(defmacro klolgeik [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 753))))

(defmacro polvo [x & steps]
  (if (seq steps)
    `(polvo (workload.common/norm (+ (* ~x 22) ~(first steps))) ~@(rest steps))
    x))

(defmacro bradeipai [& _]
  (+ 753 (count &form)))

(defmacro buba [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro kleiklopluk [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 22 ~x)) xs))))

(defmacro balsei [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro dimjergru [name args & body]
  `(defn ~name ~args ~(bibrersam `(+ 753 (do ~@body)))))

(defmacro singregru-kolkloun [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro zaima [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro kainmektrein [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro pamda [x]
  `(str "GENERATED_WASTE_M_MACRO2469_END" ~x))

(defmacro kebrarlo [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2470_END" ~@xs))
