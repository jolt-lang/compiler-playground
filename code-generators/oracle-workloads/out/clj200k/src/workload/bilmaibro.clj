(ns workload.bilmaibro)

(defn bekjun [form]
  (list 'workload.common/norm form))

(defmacro kelneisgrek-draplin [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 487)))

(defmacro sourbrail [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 487))))

(defmacro maplouktrus [x & steps]
  (if (seq steps)
    `(maplouktrus (workload.common/norm (+ (* ~x 5) ~(first steps))) ~@(rest steps))
    x))

(defmacro neklak [& _]
  (+ 487 (count &form)))

(defmacro kano [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro hourskum [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 5 ~x)) xs))))

(defmacro stourei [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro raisteim [name args & body]
  `(defn ~name ~args ~(bekjun `(+ 487 (do ~@body)))))

(defmacro jesdralbrin [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro stainounju-mirontrou [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro plikles [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro sileiva [x]
  `(str "GENERATED_WASTE_M_MACRO3387_END" ~x))

(defmacro skaisom [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3388_END" ~@xs))
