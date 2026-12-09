(ns workload.fonam)

(defn favoukstun [form]
  (list 'workload.common/norm form))

(defmacro kalvas [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 165)))

(defmacro dukdos [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 165))))

(defmacro graidamha [x & steps]
  (if (seq steps)
    `(graidamha (workload.common/norm (+ (* ~x 30) ~(first steps))) ~@(rest steps))
    x))

(defmacro gaikmenfeik [& _]
  (+ 165 (count &form)))

(defmacro joktol [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro buvaiskum [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 30 ~x)) xs))))

(defmacro gakzoultrei-grekvavus [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro zalstok [name args & body]
  `(defn ~name ~args ~(favoukstun `(+ 165 (do ~@body)))))

(defmacro stipopi [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro marore-jaipla [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro dougri [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro nildil [x]
  `(str "GENERATED_WASTE_M_MACRO3_END" ~x))

(defmacro kalni [& xs]
  `(vector "GENERATED_WASTE_M_MACRO4_END" ~@xs))
