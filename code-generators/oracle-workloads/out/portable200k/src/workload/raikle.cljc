(ns workload.raikle)

(defn klardremeim [form]
  (list 'workload.common/norm form))

(defmacro diploupous [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 203)))

(defmacro dreissai [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 203))))

(defmacro brokgrar [x & steps]
  (if (seq steps)
    `(brokgrar (workload.common/norm (+ (* ~x 21) ~(first steps))) ~@(rest steps))
    x))

(defmacro rukgourbrus [& _]
  (+ 203 (count &form)))

(defmacro klastoun-klurlosgrir [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro maideimbou-jojaim [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 21 ~x)) xs))))

(defmacro kaleikvak [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro meibrarkam [name args & body]
  `(defn ~name ~args ~(klardremeim `(+ 203 (do ~@body)))))

(defmacro keplos [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro skomfo-dreinselklair [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro zamdrir [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro panbail [x]
  `(str "GENERATED_WASTE_M_MACRO1864_END" ~x))

(defmacro tralkli [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1865_END" ~@xs))
