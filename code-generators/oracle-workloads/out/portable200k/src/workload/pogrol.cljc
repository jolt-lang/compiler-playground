(ns workload.pogrol)

(defn keihaim [form]
  (list 'workload.common/norm form))

(defmacro brakbes [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 931)))

(defmacro deilno [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 931))))

(defmacro skeitalgron [x & steps]
  (if (seq steps)
    `(skeitalgron (workload.common/norm (+ (* ~x 5) ~(first steps))) ~@(rest steps))
    x))

(defmacro kleiskami-nassta [& _]
  (+ 931 (count &form)))

(defmacro steide [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro kartol [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 5 ~x)) xs))))

(defmacro mimplu [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro raitra-lehukfai [name args & body]
  `(defn ~name ~args ~(keihaim `(+ 931 (do ~@body)))))

(defmacro mustais [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro skagreirmo [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro nisjel-pemtreisgren [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro drounegrar [x]
  `(str "GENERATED_WASTE_M_MACRO3029_END" ~x))

(defmacro margek [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3030_END" ~@xs))
