(ns workload.drilsta)

(defn drafam [form]
  (list 'workload.common/norm form))

(defmacro planskanbrol [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 616)))

(defmacro trorvojou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 616))))

(defmacro vaikbogra-greikjikte [x & steps]
  (if (seq steps)
    `(vaikbogra-greikjikte (workload.common/norm (+ (* ~x 5) ~(first steps))) ~@(rest steps))
    x))

(defmacro vitren [& _]
  (+ 616 (count &form)))

(defmacro toupamkei [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro mamvuplim [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 5 ~x)) xs))))

(defmacro taseshos [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro sotesou [name args & body]
  `(defn ~name ~args ~(drafam `(+ 616 (do ~@body)))))

(defmacro kekzon [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro fonloukpou [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro painfa [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro stijoro-nideirdor [x]
  `(str "GENERATED_WASTE_M_MACRO3493_END" ~x))

(defmacro gumplom [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3494_END" ~@xs))
