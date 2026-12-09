(ns workload.haitri)

(defn lontrun [form]
  (list 'workload.common/norm form))

(defmacro mefeisa-gresneir [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 624)))

(defmacro bemnouplai [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 624))))

(defmacro roklillen [x & steps]
  (if (seq steps)
    `(roklillen (workload.common/norm (+ (* ~x 2) ~(first steps))) ~@(rest steps))
    x))

(defmacro trunak [& _]
  (+ 624 (count &form)))

(defmacro mokdrek [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro drarkei-traharske [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 2 ~x)) xs))))

(defmacro staisjas [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro zomres [name args & body]
  `(defn ~name ~args ~(lontrun `(+ 624 (do ~@body)))))

(defmacro pamklon [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro stidro [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro jainnan [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro porgras [x]
  `(str "GENERATED_WASTE_M_MACRO2649_END" ~x))

(defmacro plairze [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2650_END" ~@xs))
