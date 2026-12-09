(ns workload.keiskarklun)

(defn leigos [form]
  (list 'workload.common/norm form))

(defmacro naiklo [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 423)))

(defmacro geilskissku [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 423))))

(defmacro treimbaleim [x & steps]
  (if (seq steps)
    `(treimbaleim (workload.common/norm (+ (* ~x 25) ~(first steps))) ~@(rest steps))
    x))

(defmacro toskuntre [& _]
  (+ 423 (count &form)))

(defmacro gomrokzeis [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro jogru [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 25 ~x)) xs))))

(defmacro plusfou [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro feisdraktos [name args & body]
  `(defn ~name ~args ~(leigos `(+ 423 (do ~@body)))))

(defmacro grainklol [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro tajer [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro stoujorfur [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro drosolgou [x]
  `(str "GENERATED_WASTE_M_MACRO1706_END" ~x))

(defmacro drastoufen [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1707_END" ~@xs))
