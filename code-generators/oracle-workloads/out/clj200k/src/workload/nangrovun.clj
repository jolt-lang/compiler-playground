(ns workload.nangrovun)

(defn stuknoulreil [form]
  (list 'workload.common/norm form))

(defmacro veskein [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 554)))

(defmacro tullo [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 554))))

(defmacro jikdras [x & steps]
  (if (seq steps)
    `(jikdras (workload.common/norm (+ (* ~x 23) ~(first steps))) ~@(rest steps))
    x))

(defmacro vonnuk [& _]
  (+ 554 (count &form)))

(defmacro klarkaldrin [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro plokfer [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 23 ~x)) xs))))

(defmacro kloutropein [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro skultrukzok [name args & body]
  `(defn ~name ~args ~(stuknoulreil `(+ 554 (do ~@body)))))

(defmacro raimjoumou [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro zekhe [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro jaspundrai [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro rigran [x]
  `(str "GENERATED_WASTE_M_MACRO2700_END" ~x))

(defmacro gaikdal-ploulstain [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2701_END" ~@xs))
