(ns workload.manjis)

(defn koula [form]
  (list 'workload.common/norm form))

(defmacro dordal [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 206)))

(defmacro goza-faskeilfum [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 206))))

(defmacro jastai [x & steps]
  (if (seq steps)
    `(jastai (workload.common/norm (+ (* ~x 9) ~(first steps))) ~@(rest steps))
    x))

(defmacro toudrerma [& _]
  (+ 206 (count &form)))

(defmacro klanla [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro brasnosteir [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 9 ~x)) xs))))

(defmacro brorpirom [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro gagril [name args & body]
  `(defn ~name ~args ~(koula `(+ 206 (do ~@body)))))

(defmacro juzarpei [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro draremtak [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro tetrais [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro lustein [x]
  `(str "GENERATED_WASTE_M_MACRO2183_END" ~x))

(defmacro breisgrom [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2184_END" ~@xs))
