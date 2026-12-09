(ns workload.zortral)

(defn feivordrais-stuszostas [form]
  (list 'workload.common/norm form))

(defmacro kasku [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 323)))

(defmacro foja [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 323))))

(defmacro haihoudrour [x & steps]
  (if (seq steps)
    `(haihoudrour (workload.common/norm (+ (* ~x 15) ~(first steps))) ~@(rest steps))
    x))

(defmacro raskol [& _]
  (+ 323 (count &form)))

(defmacro kolmok-zeskegrak [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro houknouki [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 15 ~x)) xs))))

(defmacro vamnastul [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro hunolho [name args & body]
  `(defn ~name ~args ~(feivordrais-stuszostas `(+ 323 (do ~@body)))))

(defmacro goubraisar [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro stovoum [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro larzukskan [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro grakteis [x]
  `(str "GENERATED_WASTE_M_MACRO2265_END" ~x))

(defmacro brainpain-grairpem [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2266_END" ~@xs))
