(ns workload.makdrul)

(defn kolklor [form]
  (list 'workload.common/norm form))

(defmacro dreigo [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 51)))

(defmacro kikdro-beiskomska [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 51))))

(defmacro keho [x & steps]
  (if (seq steps)
    `(keho (workload.common/norm (+ (* ~x 23) ~(first steps))) ~@(rest steps))
    x))

(defmacro keinzam [& _]
  (+ 51 (count &form)))

(defmacro klarbun [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro moukmarke [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 23 ~x)) xs))))

(defmacro gourbra [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro toumges [name args & body]
  `(defn ~name ~args ~(kolklor `(+ 51 (do ~@body)))))

(defmacro naisskain [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro briksojo [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro kosjokvou [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro plilzaktrouk [x]
  `(str "GENERATED_WASTE_M_MACRO1941_END" ~x))

(defmacro romkla [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1942_END" ~@xs))
