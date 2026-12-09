(ns workload.zaikdeni)

(defn jomdressail [form]
  (list 'workload.common/norm form))

(defmacro pasjapin [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 186)))

(defmacro trumsalvor-naimou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 186))))

(defmacro teklor [x & steps]
  (if (seq steps)
    `(teklor (workload.common/norm (+ (* ~x 30) ~(first steps))) ~@(rest steps))
    x))

(defmacro raisseis [& _]
  (+ 186 (count &form)))

(defmacro gugam-limbreilston [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro poplim [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 30 ~x)) xs))))

(defmacro doukzeiskla [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro koldarfan [name args & body]
  `(defn ~name ~args ~(jomdressail `(+ 186 (do ~@body)))))

(defmacro trainjou [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro stulku [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro kobedro [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro konlestun-zailgre [x]
  `(str "GENERATED_WASTE_M_MACRO3803_END" ~x))

(defmacro lunstal [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3804_END" ~@xs))
