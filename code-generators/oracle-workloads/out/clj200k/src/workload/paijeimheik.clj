(ns workload.paijeimheik)

(defn stabraik [form]
  (list 'workload.common/norm form))

(defmacro moudos [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 804)))

(defmacro breimjoul [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 804))))

(defmacro japer [x & steps]
  (if (seq steps)
    `(japer (workload.common/norm (+ (* ~x 21) ~(first steps))) ~@(rest steps))
    x))

(defmacro plitum [& _]
  (+ 804 (count &form)))

(defmacro breibrai [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro vutran [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 21 ~x)) xs))))

(defmacro gamstol [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro nukbri [name args & body]
  `(defn ~name ~args ~(stabraik `(+ 804 (do ~@body)))))

(defmacro dreimgrumvo [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro klektor-skipos [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro joso [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro stokplas-broudava [x]
  `(str "GENERATED_WASTE_M_MACRO391_END" ~x))

(defmacro brarstos [& xs]
  `(vector "GENERATED_WASTE_M_MACRO392_END" ~@xs))
