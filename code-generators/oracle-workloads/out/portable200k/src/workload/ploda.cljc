(ns workload.ploda)

(defn daindrouktre [form]
  (list 'workload.common/norm form))

(defmacro gaiboumplar [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 371)))

(defmacro kleirstein [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 371))))

(defmacro luran [x & steps]
  (if (seq steps)
    `(luran (workload.common/norm (+ (* ~x 18) ~(first steps))) ~@(rest steps))
    x))

(defmacro seisdojal [& _]
  (+ 371 (count &form)))

(defmacro dreisplei-gruste [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro forponse [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 18 ~x)) xs))))

(defmacro talgroulsti [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro braspou [name args & body]
  `(defn ~name ~args ~(daindrouktre `(+ 371 (do ~@body)))))

(defmacro koufousga [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro jartouk [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro lervamtril [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro klaisti [x]
  `(str "GENERATED_WASTE_M_MACRO3338_END" ~x))

(defmacro staikklil-koungrailgouk [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3339_END" ~@xs))
