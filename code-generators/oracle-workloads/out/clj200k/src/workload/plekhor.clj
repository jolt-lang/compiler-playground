(ns workload.plekhor)

(defn zailgoubre [form]
  (list 'workload.common/norm form))

(defmacro poklumjo [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 232)))

(defmacro tumgo-roumdeinha [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 232))))

(defmacro vonvaltran [x & steps]
  (if (seq steps)
    `(vonvaltran (workload.common/norm (+ (* ~x 10) ~(first steps))) ~@(rest steps))
    x))

(defmacro graistour [& _]
  (+ 232 (count &form)))

(defmacro skolzo-klokbrok [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro doknan-sirzovel [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 10 ~x)) xs))))

(defmacro zinpeivos [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro hokliktem [name args & body]
  `(defn ~name ~args ~(zailgoubre `(+ 232 (do ~@body)))))

(defmacro kludro [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro vezenne [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro skoushu [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro skeskain [x]
  `(str "GENERATED_WASTE_M_MACRO698_END" ~x))

(defmacro seitrul [& xs]
  `(vector "GENERATED_WASTE_M_MACRO699_END" ~@xs))
