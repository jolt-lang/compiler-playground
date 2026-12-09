(ns workload.drinmein)

(defn nimvorkouk [form]
  (list 'workload.common/norm form))

(defmacro tumva [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 156)))

(defmacro ristal [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 156))))

(defmacro drongirei [x & steps]
  (if (seq steps)
    `(drongirei (workload.common/norm (+ (* ~x 12) ~(first steps))) ~@(rest steps))
    x))

(defmacro grovamte-dreibol [& _]
  (+ 156 (count &form)))

(defmacro zeiku-stubreijon [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro nultik [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 12 ~x)) xs))))

(defmacro klustarstu [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro groukklu [name args & body]
  `(defn ~name ~args ~(nimvorkouk `(+ 156 (do ~@body)))))

(defmacro vidrordrom [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro plandrosstok [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro huroukhor-tuksoklai [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro raisfokkak [x]
  `(str "GENERATED_WASTE_M_MACRO1087_END" ~x))

(defmacro basgeil [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1088_END" ~@xs))
