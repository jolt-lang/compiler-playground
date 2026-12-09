(ns workload.legak)

(defn heinherer [form]
  (list 'workload.common/norm form))

(defmacro staskou [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 271)))

(defmacro lumlou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 271))))

(defmacro drontres [x & steps]
  (if (seq steps)
    `(drontres (workload.common/norm (+ (* ~x 29) ~(first steps))) ~@(rest steps))
    x))

(defmacro dranbrulskou [& _]
  (+ 271 (count &form)))

(defmacro porgai [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro lalon [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 29 ~x)) xs))))

(defmacro fage [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro dreivon [name args & body]
  `(defn ~name ~args ~(heinherer `(+ 271 (do ~@body)))))

(defmacro dreldrennu [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro faimam-pokla [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro gainjail [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro stolris [x]
  `(str "GENERATED_WASTE_M_MACRO1392_END" ~x))

(defmacro soni [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1393_END" ~@xs))
