(ns workload.zaben)

(defn zeimsti [form]
  (list 'workload.common/norm form))

(defmacro grilbagrer [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 277)))

(defmacro grudremva [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 277))))

(defmacro noukartraim [x & steps]
  (if (seq steps)
    `(noukartraim (workload.common/norm (+ (* ~x 27) ~(first steps))) ~@(rest steps))
    x))

(defmacro pustour [& _]
  (+ 277 (count &form)))

(defmacro brakpair [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro nainkaiplaik [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 27 ~x)) xs))))

(defmacro skondujul [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro pomvou [name args & body]
  `(defn ~name ~args ~(zeimsti `(+ 277 (do ~@body)))))

(defmacro tosska-greshudeis [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro noszor [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro pleiknonlous [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro heifa [x]
  `(str "GENERATED_WASTE_M_MACRO2855_END" ~x))

(defmacro skeikplour [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2856_END" ~@xs))
