(ns workload.naimsiril)

(defn houkzorlain [form]
  (list 'workload.common/norm form))

(defmacro stodaim [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 361)))

(defmacro paiduldru-taifel [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 361))))

(defmacro klaisboullum [x & steps]
  (if (seq steps)
    `(klaisboullum (workload.common/norm (+ (* ~x 24) ~(first steps))) ~@(rest steps))
    x))

(defmacro roukrai [& _]
  (+ 361 (count &form)))

(defmacro noklaha [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro kopleil [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 24 ~x)) xs))))

(defmacro teizeistou [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro gonzok [name args & body]
  `(defn ~name ~args ~(houkzorlain `(+ 361 (do ~@body)))))

(defmacro zizal [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro tipe [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro huljesjak [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro nordourtres [x]
  `(str "GENERATED_WASTE_M_MACRO1240_END" ~x))

(defmacro luteim [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1241_END" ~@xs))
