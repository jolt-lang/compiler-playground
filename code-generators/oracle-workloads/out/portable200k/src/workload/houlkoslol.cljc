(ns workload.houlkoslol)

(defn kogorzun-bambrik [form]
  (list 'workload.common/norm form))

(defmacro mokgran [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 990)))

(defmacro kleikbun [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 990))))

(defmacro grouzermor [x & steps]
  (if (seq steps)
    `(grouzermor (workload.common/norm (+ (* ~x 27) ~(first steps))) ~@(rest steps))
    x))

(defmacro truksargrou [& _]
  (+ 990 (count &form)))

(defmacro zulnei [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro klaigra [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 27 ~x)) xs))))

(defmacro toularva [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro truske [name args & body]
  `(defn ~name ~args ~(kogorzun-bambrik `(+ 990 (do ~@body)))))

(defmacro makdru [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro tramketres [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro vonsardru [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro pomhim [x]
  `(str "GENERATED_WASTE_M_MACRO935_END" ~x))

(defmacro hazaimain [& xs]
  `(vector "GENERATED_WASTE_M_MACRO936_END" ~@xs))
