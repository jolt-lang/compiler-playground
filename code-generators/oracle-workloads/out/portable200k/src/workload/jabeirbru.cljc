(ns workload.jabeirbru)

(defn greitremtou [form]
  (list 'workload.common/norm form))

(defmacro lainplazil [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 434)))

(defmacro fadrousjaim [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 434))))

(defmacro zaimko [x & steps]
  (if (seq steps)
    `(zaimko (workload.common/norm (+ (* ~x 17) ~(first steps))) ~@(rest steps))
    x))

(defmacro saifaikbram [& _]
  (+ 434 (count &form)))

(defmacro rainvokval-vobeis [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro nesklou [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 17 ~x)) xs))))

(defmacro skuklo [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro largraim-stiplitais [name args & body]
  `(defn ~name ~args ~(greitremtou `(+ 434 (do ~@body)))))

(defmacro lirtram [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro fakskolbai [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro zulni [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro gozi [x]
  `(str "GENERATED_WASTE_M_MACRO159_END" ~x))

(defmacro zorvanzeis [& xs]
  `(vector "GENERATED_WASTE_M_MACRO160_END" ~@xs))
