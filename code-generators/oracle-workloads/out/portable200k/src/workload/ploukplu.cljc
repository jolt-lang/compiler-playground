(ns workload.ploukplu)

(defn nougu-birhikra [form]
  (list 'workload.common/norm form))

(defmacro fargis [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 157)))

(defmacro dofik [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 157))))

(defmacro sekhulom [x & steps]
  (if (seq steps)
    `(sekhulom (workload.common/norm (+ (* ~x 23) ~(first steps))) ~@(rest steps))
    x))

(defmacro meikma [& _]
  (+ 157 (count &form)))

(defmacro goskla [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro trolkidri [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 23 ~x)) xs))))

(defmacro rohadraim-lairfon [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro skouhi-mobrou [name args & body]
  `(defn ~name ~args ~(nougu-birhikra `(+ 157 (do ~@body)))))

(defmacro boplan [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro naskoknei [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro famsukklaik [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro kuvoushai [x]
  `(str "GENERATED_WASTE_M_MACRO1011_END" ~x))

(defmacro drujellin [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1012_END" ~@xs))
