(ns workload.lakgri)

(defn lomil [form]
  (list 'workload.common/norm form))

(defmacro jubrute [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 300)))

(defmacro klolpon [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 300))))

(defmacro dransaife [x & steps]
  (if (seq steps)
    `(dransaife (workload.common/norm (+ (* ~x 13) ~(first steps))) ~@(rest steps))
    x))

(defmacro bragrolbik [& _]
  (+ 300 (count &form)))

(defmacro kobulga [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro kloljanmom [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 13 ~x)) xs))))

(defmacro gumve [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro zousku [name args & body]
  `(defn ~name ~args ~(lomil `(+ 300 (do ~@body)))))

(defmacro stovokguk [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro hokjik [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro peifumgair [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro tusdeil [x]
  `(str "GENERATED_WASTE_M_MACRO624_END" ~x))

(defmacro jertomsin [& xs]
  `(vector "GENERATED_WASTE_M_MACRO625_END" ~@xs))
