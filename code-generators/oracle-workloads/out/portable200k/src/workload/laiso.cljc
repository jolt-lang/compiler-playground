(ns workload.laiso)

(defn hosku [form]
  (list 'workload.common/norm form))

(defmacro skilno [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 964)))

(defmacro gratorgam [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 964))))

(defmacro klostondi [x & steps]
  (if (seq steps)
    `(klostondi (workload.common/norm (+ (* ~x 26) ~(first steps))) ~@(rest steps))
    x))

(defmacro goumkasmom [& _]
  (+ 964 (count &form)))

(defmacro kouzaireir [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro gome-maikvaisklim [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 26 ~x)) xs))))

(defmacro kluskilmo [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro grejarus [name args & body]
  `(defn ~name ~args ~(hosku `(+ 964 (do ~@body)))))

(defmacro rondrouskei [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro stogazil [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro foukjaisnu [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro vannei [x]
  `(str "GENERATED_WASTE_M_MACRO2956_END" ~x))

(defmacro heizakain [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2957_END" ~@xs))
