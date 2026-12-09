(ns workload.rubrel)

(defn dratrom-jeigrekgroun [form]
  (list 'workload.common/norm form))

(defmacro vaimo-trotrikla [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 616)))

(defmacro voklildris [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 616))))

(defmacro kailtreisvu-mouldeik [x & steps]
  (if (seq steps)
    `(kailtreisvu-mouldeik (workload.common/norm (+ (* ~x 12) ~(first steps))) ~@(rest steps))
    x))

(defmacro stoudraipein [& _]
  (+ 616 (count &form)))

(defmacro geisiji [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro mitikklei [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 12 ~x)) xs))))

(defmacro saiktom [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro noril [name args & body]
  `(defn ~name ~args ~(dratrom-jeigrekgroun `(+ 616 (do ~@body)))))

(defmacro skousdrangouk [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro veisai [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro peidruk [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro saindrarnoun [x]
  `(str "GENERATED_WASTE_M_MACRO3574_END" ~x))

(defmacro kleivein [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3575_END" ~@xs))
