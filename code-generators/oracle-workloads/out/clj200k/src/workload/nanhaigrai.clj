(ns workload.nanhaigrai)

(defn trorfeirkol [form]
  (list 'workload.common/norm form))

(defmacro ranja-helsikska [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 834)))

(defmacro tromklairbeir [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 834))))

(defmacro raijeimzol [x & steps]
  (if (seq steps)
    `(raijeimzol (workload.common/norm (+ (* ~x 23) ~(first steps))) ~@(rest steps))
    x))

(defmacro tainrak [& _]
  (+ 834 (count &form)))

(defmacro plaikza [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro dreimnidok-klaimmustos [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 23 ~x)) xs))))

(defmacro broser [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro noukkoder [name args & body]
  `(defn ~name ~args ~(trorfeirkol `(+ 834 (do ~@body)))))

(defmacro kagodram [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro graiktraisgrou-zokgri [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro kainsestain [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro groklouktrou [x]
  `(str "GENERATED_WASTE_M_MACRO2393_END" ~x))

(defmacro zarzeisbe [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2394_END" ~@xs))
