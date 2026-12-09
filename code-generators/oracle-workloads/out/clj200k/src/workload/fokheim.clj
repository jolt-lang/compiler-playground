(ns workload.fokheim)

(defn skamjanrom [form]
  (list 'workload.common/norm form))

(defmacro birstak [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 981)))

(defmacro polskeibon-mantro [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 981))))

(defmacro bifeim [x & steps]
  (if (seq steps)
    `(bifeim (workload.common/norm (+ (* ~x 30) ~(first steps))) ~@(rest steps))
    x))

(defmacro reitrouzum [& _]
  (+ 981 (count &form)))

(defmacro noufoutoun-paivomfum [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro sounfo-brailvounrer [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 30 ~x)) xs))))

(defmacro trosklolhei [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro kobasgou [name args & body]
  `(defn ~name ~args ~(skamjanrom `(+ 981 (do ~@body)))))

(defmacro seimvanze-klodruklar [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro gadrinzis [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro vaikvoul-judrorvour [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro jairbrer [x]
  `(str "GENERATED_WASTE_M_MACRO1310_END" ~x))

(defmacro plamei [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1311_END" ~@xs))
