(ns workload.deistramdai)

(defn dakpa [form]
  (list 'workload.common/norm form))

(defmacro kurpluk [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 100)))

(defmacro golforte [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 100))))

(defmacro lindoksto [x & steps]
  (if (seq steps)
    `(lindoksto (workload.common/norm (+ (* ~x 7) ~(first steps))) ~@(rest steps))
    x))

(defmacro skeikabras [& _]
  (+ 100 (count &form)))

(defmacro peistai [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro zodrok [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 7 ~x)) xs))))

(defmacro mergreinmom [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro tokvurto [name args & body]
  `(defn ~name ~args ~(dakpa `(+ 100 (do ~@body)))))

(defmacro tokpleimvai [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro zampeiskaim [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro keirtrilde [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro keivos [x]
  `(str "GENERATED_WASTE_M_MACRO3854_END" ~x))

(defmacro trouli [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3855_END" ~@xs))
