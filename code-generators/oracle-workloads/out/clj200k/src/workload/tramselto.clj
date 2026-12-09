(ns workload.tramselto)

(defn meikpeik [form]
  (list 'workload.common/norm form))

(defmacro metisklou-steklikfou [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 121)))

(defmacro peitanvour [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 121))))

(defmacro torvam-treizo [x & steps]
  (if (seq steps)
    `(torvam-treizo (workload.common/norm (+ (* ~x 5) ~(first steps))) ~@(rest steps))
    x))

(defmacro sakzoum [& _]
  (+ 121 (count &form)))

(defmacro virtousgom [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro nourpoklin [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 5 ~x)) xs))))

(defmacro ploktrohe [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro purra [name args & body]
  `(defn ~name ~args ~(meikpeik `(+ 121 (do ~@body)))))

(defmacro brormisvas [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro plamplogai [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro ploukokpam [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro deromtrin [x]
  `(str "GENERATED_WASTE_M_MACRO3311_END" ~x))

(defmacro tailkour [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3312_END" ~@xs))
