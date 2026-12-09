(ns workload.skamozi)

(defn skaivor [form]
  (list 'workload.common/norm form))

(defmacro bopeistek [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 146)))

(defmacro laskukos [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 146))))

(defmacro vanbro-broutrokplun [x & steps]
  (if (seq steps)
    `(vanbro-broutrokplun (workload.common/norm (+ (* ~x 6) ~(first steps))) ~@(rest steps))
    x))

(defmacro lofa [& _]
  (+ 146 (count &form)))

(defmacro hiskel [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro koulsul [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 6 ~x)) xs))))

(defmacro bugro [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro remjailla [name args & body]
  `(defn ~name ~args ~(skaivor `(+ 146 (do ~@body)))))

(defmacro gronaik [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro tamzortru [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro stotemsai [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro skopou [x]
  `(str "GENERATED_WASTE_M_MACRO1852_END" ~x))

(defmacro skefadu [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1853_END" ~@xs))
