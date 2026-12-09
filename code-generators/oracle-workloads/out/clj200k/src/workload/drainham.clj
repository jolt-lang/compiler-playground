(ns workload.drainham)

(defn nokkokskul-dusmei [form]
  (list 'workload.common/norm form))

(defmacro tomjeirstak [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 207)))

(defmacro melfo-feinplai [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 207))))

(defmacro fesfalki [x & steps]
  (if (seq steps)
    `(fesfalki (workload.common/norm (+ (* ~x 29) ~(first steps))) ~@(rest steps))
    x))

(defmacro daskerkim [& _]
  (+ 207 (count &form)))

(defmacro kloukjosbrik [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro lomsa [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 29 ~x)) xs))))

(defmacro vaktronos [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro laipak [name args & body]
  `(defn ~name ~args ~(nokkokskul-dusmei `(+ 207 (do ~@body)))))

(defmacro grastam-sasas [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro rirdrusgre [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro bainkli-halhaipan [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro zastro [x]
  `(str "GENERATED_WASTE_M_MACRO1234_END" ~x))

(defmacro klujairkle [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1235_END" ~@xs))
