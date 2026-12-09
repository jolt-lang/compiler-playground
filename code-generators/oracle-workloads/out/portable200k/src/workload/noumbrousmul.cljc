(ns workload.noumbrousmul)

(defn zespahe [form]
  (list 'workload.common/norm form))

(defmacro skounkainplik [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 428)))

(defmacro tuborvi [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 428))))

(defmacro gouskeijouk [x & steps]
  (if (seq steps)
    `(gouskeijouk (workload.common/norm (+ (* ~x 19) ~(first steps))) ~@(rest steps))
    x))

(defmacro moukan [& _]
  (+ 428 (count &form)))

(defmacro draplamka [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro vile [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 19 ~x)) xs))))

(defmacro pomsaba [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro stolgrouldek [name args & body]
  `(defn ~name ~args ~(zespahe `(+ 428 (do ~@body)))))

(defmacro lemmom [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro kosparjal [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro klarosok [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro drouksabai [x]
  `(str "GENERATED_WASTE_M_MACRO2020_END" ~x))

(defmacro gaimvain [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2021_END" ~@xs))
