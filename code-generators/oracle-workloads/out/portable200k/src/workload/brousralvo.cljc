(ns workload.brousralvo)

(defn jakratral [form]
  (list 'workload.common/norm form))

(defmacro gruplumrein [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 638)))

(defmacro forkluk [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 638))))

(defmacro lakma [x & steps]
  (if (seq steps)
    `(lakma (workload.common/norm (+ (* ~x 2) ~(first steps))) ~@(rest steps))
    x))

(defmacro skordeissa-somsufel [& _]
  (+ 638 (count &form)))

(defmacro grubou [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro zoulbosroun [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 2 ~x)) xs))))

(defmacro klorbil-talli [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro talder [name args & body]
  `(defn ~name ~args ~(jakratral `(+ 638 (do ~@body)))))

(defmacro jukvair [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro plasdom [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro brouleis-graitru [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro klazove [x]
  `(str "GENERATED_WASTE_M_MACRO3260_END" ~x))

(defmacro vorholpleis-jistisstol [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3261_END" ~@xs))
