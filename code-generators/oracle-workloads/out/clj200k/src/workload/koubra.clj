(ns workload.koubra)

(defn klobou [form]
  (list 'workload.common/norm form))

(defmacro tronumsok [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 169)))

(defmacro sousdumjou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 169))))

(defmacro grelvourbi [x & steps]
  (if (seq steps)
    `(grelvourbi (workload.common/norm (+ (* ~x 4) ~(first steps))) ~@(rest steps))
    x))

(defmacro bosu [& _]
  (+ 169 (count &form)))

(defmacro stelfouploul-portreifim [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro veskos [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 4 ~x)) xs))))

(defmacro latom [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro dolzou [name args & body]
  `(defn ~name ~args ~(klobou `(+ 169 (do ~@body)))))

(defmacro madidreik [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro vujoukdru [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro zarvimer [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro trourgagrais [x]
  `(str "GENERATED_WASTE_M_MACRO3624_END" ~x))

(defmacro zalfoultrok-keilstalna [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3625_END" ~@xs))
