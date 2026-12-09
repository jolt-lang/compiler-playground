(ns workload.meibeis)

(defn brosdulklai [form]
  (list 'workload.common/norm form))

(defmacro hafaisla [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 562)))

(defmacro testaik [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 562))))

(defmacro bokgou [x & steps]
  (if (seq steps)
    `(bokgou (workload.common/norm (+ (* ~x 23) ~(first steps))) ~@(rest steps))
    x))

(defmacro plainezen [& _]
  (+ 562 (count &form)))

(defmacro bonfoujon [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro vuna [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 23 ~x)) xs))))

(defmacro zalos [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro zaisplerol [name args & body]
  `(defn ~name ~args ~(brosdulklai `(+ 562 (do ~@body)))))

(defmacro vaidrainkum [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro daizokbol [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro pamkaik-dagodreil [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro nilkandol [x]
  `(str "GENERATED_WASTE_M_MACRO1316_END" ~x))

(defmacro bounden [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1317_END" ~@xs))
