(ns workload.dira)

(defn loubase [form]
  (list 'workload.common/norm form))

(defmacro skanskomtre [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 836)))

(defmacro rousklen [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 836))))

(defmacro mavomzir-piklushes [x & steps]
  (if (seq steps)
    `(mavomzir-piklushes (workload.common/norm (+ (* ~x 10) ~(first steps))) ~@(rest steps))
    x))

(defmacro samsoris [& _]
  (+ 836 (count &form)))

(defmacro stoktror-desirkoul [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro luskamdum [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 10 ~x)) xs))))

(defmacro zolnuspoum [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro nulsarsom [name args & body]
  `(defn ~name ~args ~(loubase `(+ 836 (do ~@body)))))

(defmacro stamskas-hondou [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro gazasgri [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro bagrais-traisei [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro rousjomo [x]
  `(str "GENERATED_WASTE_M_MACRO2418_END" ~x))

(defmacro plelreirstein [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2419_END" ~@xs))
