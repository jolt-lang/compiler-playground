(ns workload.treikpousda)

(defn baildulbram [form]
  (list 'workload.common/norm form))

(defmacro nordeirza [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 416)))

(defmacro dezafar [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 416))))

(defmacro peinortom [x & steps]
  (if (seq steps)
    `(peinortom (workload.common/norm (+ (* ~x 31) ~(first steps))) ~@(rest steps))
    x))

(defmacro fosonkou [& _]
  (+ 416 (count &form)))

(defmacro skaintefok [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro raknoskai [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 31 ~x)) xs))))

(defmacro trissto [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro ronaho [name args & body]
  `(defn ~name ~args ~(baildulbram `(+ 416 (do ~@body)))))

(defmacro femdra [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro heijeiktur [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro dainhol [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro skomgrol [x]
  `(str "GENERATED_WASTE_M_MACRO621_END" ~x))

(defmacro noplamtro [& xs]
  `(vector "GENERATED_WASTE_M_MACRO622_END" ~@xs))
