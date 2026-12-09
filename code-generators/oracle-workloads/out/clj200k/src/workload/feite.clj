(ns workload.feite)

(defn tronginno [form]
  (list 'workload.common/norm form))

(defmacro nonbraplor [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 751)))

(defmacro vugi [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 751))))

(defmacro dousto [x & steps]
  (if (seq steps)
    `(dousto (workload.common/norm (+ (* ~x 9) ~(first steps))) ~@(rest steps))
    x))

(defmacro noltrour [& _]
  (+ 751 (count &form)))

(defmacro punplei [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro staimplirhei-leilvou [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 9 ~x)) xs))))

(defmacro puslogi [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro pisrakfeir [name args & body]
  `(defn ~name ~args ~(tronginno `(+ 751 (do ~@body)))))

(defmacro roljeik [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro loulpleilmoun [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro breisskeikleil [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro klaisobous [x]
  `(str "GENERATED_WASTE_M_MACRO3005_END" ~x))

(defmacro draskanbam [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3006_END" ~@xs))
