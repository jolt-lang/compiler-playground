(ns workload.fagaikouk)

(defn tairfaik [form]
  (list 'workload.common/norm form))

(defmacro hirgris [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 811)))

(defmacro pouldok [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 811))))

(defmacro sirboummor [x & steps]
  (if (seq steps)
    `(sirboummor (workload.common/norm (+ (* ~x 23) ~(first steps))) ~@(rest steps))
    x))

(defmacro vopalou [& _]
  (+ 811 (count &form)))

(defmacro motrir [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro soukgraso [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 23 ~x)) xs))))

(defmacro taloukvar [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro jerkujin [name args & body]
  `(defn ~name ~args ~(tairfaik `(+ 811 (do ~@body)))))

(defmacro troklosgo [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro melskatrous [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro steiklal [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro klopaste [x]
  `(str "GENERATED_WASTE_M_MACRO164_END" ~x))

(defmacro nailjeibeis [& xs]
  `(vector "GENERATED_WASTE_M_MACRO165_END" ~@xs))
