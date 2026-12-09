(ns workload.mafek)

(defn tomampei [form]
  (list 'workload.common/norm form))

(defmacro baigumkam [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 323)))

(defmacro plaissous [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 323))))

(defmacro talklom-kaikdeinzoum [x & steps]
  (if (seq steps)
    `(talklom-kaikdeinzoum (workload.common/norm (+ (* ~x 24) ~(first steps))) ~@(rest steps))
    x))

(defmacro talhoude [& _]
  (+ 323 (count &form)))

(defmacro ziksoupli [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro dilgrar [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 24 ~x)) xs))))

(defmacro kleislainplak [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro vigosplei [name args & body]
  `(defn ~name ~args ~(tomampei `(+ 323 (do ~@body)))))

(defmacro lojeil [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro meimaik-plimdri [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro rukstomplum [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro keije [x]
  `(str "GENERATED_WASTE_M_MACRO1619_END" ~x))

(defmacro lasvardro [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1620_END" ~@xs))
