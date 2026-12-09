(ns workload.jebam)

(defn saiplalrim-zenvou [form]
  (list 'workload.common/norm form))

(defmacro veilstomfei [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 608)))

(defmacro loutailvus [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 608))))

(defmacro broknok-zeinro [x & steps]
  (if (seq steps)
    `(broknok-zeinro (workload.common/norm (+ (* ~x 28) ~(first steps))) ~@(rest steps))
    x))

(defmacro troumklo [& _]
  (+ 608 (count &form)))

(defmacro boutralair [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro kuskubra [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 28 ~x)) xs))))

(defmacro fektrun [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro jaikgro [name args & body]
  `(defn ~name ~args ~(saiplalrim-zenvou `(+ 608 (do ~@body)))))

(defmacro laidrek-klerklartre [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro jaigodo [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro debeinfer [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro deiltrak [x]
  `(str "GENERATED_WASTE_M_MACRO3238_END" ~x))

(defmacro klurstiksour [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3239_END" ~@xs))
