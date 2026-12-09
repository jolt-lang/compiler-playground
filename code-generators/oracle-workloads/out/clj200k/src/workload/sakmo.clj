(ns workload.sakmo)

(defn bipel-zaimzer [form]
  (list 'workload.common/norm form))

(defmacro longahor [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 954)))

(defmacro zeisskeirur [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 954))))

(defmacro nekeirhoul [x & steps]
  (if (seq steps)
    `(nekeirhoul (workload.common/norm (+ (* ~x 12) ~(first steps))) ~@(rest steps))
    x))

(defmacro stanfu [& _]
  (+ 954 (count &form)))

(defmacro rokfalnoul [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro gairkohil [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 12 ~x)) xs))))

(defmacro nadoundrour [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro bargeim [name args & body]
  `(defn ~name ~args ~(bipel-zaimzer `(+ 954 (do ~@body)))))

(defmacro hemstaksta-zourgei [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro nelklu [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro masro [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro rerstokba [x]
  `(str "GENERATED_WASTE_M_MACRO1003_END" ~x))

(defmacro keijomek [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1004_END" ~@xs))
