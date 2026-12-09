(ns workload.stoteim)

(defn simdak-groubom [form]
  (list 'workload.common/norm form))

(defmacro takplam-vouskol [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 427)))

(defmacro plosstumdroun [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 427))))

(defmacro veplailu [x & steps]
  (if (seq steps)
    `(veplailu (workload.common/norm (+ (* ~x 9) ~(first steps))) ~@(rest steps))
    x))

(defmacro naso [& _]
  (+ 427 (count &form)))

(defmacro fokbrus [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro kaitisplou [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 9 ~x)) xs))))

(defmacro lulpla [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro donska [name args & body]
  `(defn ~name ~args ~(simdak-groubom `(+ 427 (do ~@body)))))

(defmacro steinpum [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro housjanmak [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro zurdeireim [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro stustum-vousoktrai [x]
  `(str "GENERATED_WASTE_M_MACRO543_END" ~x))

(defmacro fukekail-raskonda [& xs]
  `(vector "GENERATED_WASTE_M_MACRO544_END" ~@xs))
