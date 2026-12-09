(ns workload.goganik)

(defn troulkou-nortrusbrail [form]
  (list 'workload.common/norm form))

(defmacro rekraiju [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 210)))

(defmacro grohes [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 210))))

(defmacro loramfai [x & steps]
  (if (seq steps)
    `(loramfai (workload.common/norm (+ (* ~x 7) ~(first steps))) ~@(rest steps))
    x))

(defmacro dirsterzol [& _]
  (+ 210 (count &form)))

(defmacro zomtrol [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro brokskol [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 7 ~x)) xs))))

(defmacro kleirnalpleil [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro kleinsteplain [name args & body]
  `(defn ~name ~args ~(troulkou-nortrusbrail `(+ 210 (do ~@body)))))

(defmacro berstarde [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro pleiljol [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro zomrus [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro feipes-meiltinan [x]
  `(str "GENERATED_WASTE_M_MACRO2237_END" ~x))

(defmacro lubo [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2238_END" ~@xs))
