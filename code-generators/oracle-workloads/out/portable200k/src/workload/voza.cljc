(ns workload.voza)

(defn behenskam [form]
  (list 'workload.common/norm form))

(defmacro trollan-bouklam [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 75)))

(defmacro kantrainsou-gesgom [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 75))))

(defmacro klisskai-klakgra [x & steps]
  (if (seq steps)
    `(klisskai-klakgra (workload.common/norm (+ (* ~x 4) ~(first steps))) ~@(rest steps))
    x))

(defmacro pomboham-ploumplei [& _]
  (+ 75 (count &form)))

(defmacro druplairfei [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro brebraim [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 4 ~x)) xs))))

(defmacro bairdivi [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro hakpi [name args & body]
  `(defn ~name ~args ~(behenskam `(+ 75 (do ~@body)))))

(defmacro gitar [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro haigenskair [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro dousdan [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro darfik [x]
  `(str "GENERATED_WASTE_M_MACRO2575_END" ~x))

(defmacro hondo [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2576_END" ~@xs))
