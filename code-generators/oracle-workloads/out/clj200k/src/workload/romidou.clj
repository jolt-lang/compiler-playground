(ns workload.romidou)

(defn beiktusrou [form]
  (list 'workload.common/norm form))

(defmacro vosjemskan [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 396)))

(defmacro doutreikri [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 396))))

(defmacro motruldrou-mebra [x & steps]
  (if (seq steps)
    `(motruldrou-mebra (workload.common/norm (+ (* ~x 18) ~(first steps))) ~@(rest steps))
    x))

(defmacro toupou [& _]
  (+ 396 (count &form)))

(defmacro kursolheis [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro kliskous [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 18 ~x)) xs))))

(defmacro baildraltouk [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro klouskounu-popo [name args & body]
  `(defn ~name ~args ~(beiktusrou `(+ 396 (do ~@body)))))

(defmacro geimgoukdrar [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro mouseigror [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro hounpleil [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro plertai [x]
  `(str "GENERATED_WASTE_M_MACRO2157_END" ~x))

(defmacro jaikdogor [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2158_END" ~@xs))
