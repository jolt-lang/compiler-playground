(ns workload.lotek)

(defn skozour [form]
  (list 'workload.common/norm form))

(defmacro goloubro [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 382)))

(defmacro mategou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 382))))

(defmacro dakleimfou [x & steps]
  (if (seq steps)
    `(dakleimfou (workload.common/norm (+ (* ~x 18) ~(first steps))) ~@(rest steps))
    x))

(defmacro lulbroul [& _]
  (+ 382 (count &form)))

(defmacro grijikhar [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro pamrairklis [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 18 ~x)) xs))))

(defmacro stouzaismi [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro jainbrou [name args & body]
  `(defn ~name ~args ~(skozour `(+ 382 (do ~@body)))))

(defmacro kolhajan [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro traimklu [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro droulhus [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro trelsorskoum [x]
  `(str "GENERATED_WASTE_M_MACRO1159_END" ~x))

(defmacro jeikum [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1160_END" ~@xs))
