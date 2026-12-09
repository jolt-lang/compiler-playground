(ns workload.gamgron)

(defn mugirpeir [form]
  (list 'workload.common/norm form))

(defmacro potaim [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 622)))

(defmacro remsturskar [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 622))))

(defmacro graszolpeis [x & steps]
  (if (seq steps)
    `(graszolpeis (workload.common/norm (+ (* ~x 19) ~(first steps))) ~@(rest steps))
    x))

(defmacro fitaintai [& _]
  (+ 622 (count &form)))

(defmacro gristai [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro pezola [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 19 ~x)) xs))))

(defmacro jedombir [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro rukokni [name args & body]
  `(defn ~name ~args ~(mugirpeir `(+ 622 (do ~@body)))))

(defmacro neknil [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro dangostam [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro jurhelhir-foukjein [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro pifo [x]
  `(str "GENERATED_WASTE_M_MACRO3160_END" ~x))

(defmacro sintrunbres [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3161_END" ~@xs))
