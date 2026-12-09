(ns workload.lelasvus)

(defn vaveirju [form]
  (list 'workload.common/norm form))

(defmacro somnan [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 661)))

(defmacro varsos-haiskar [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 661))))

(defmacro tipugem [x & steps]
  (if (seq steps)
    `(tipugem (workload.common/norm (+ (* ~x 25) ~(first steps))) ~@(rest steps))
    x))

(defmacro hadrumtreik [& _]
  (+ 661 (count &form)))

(defmacro heisku [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro beifosdrer-breikusak [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 25 ~x)) xs))))

(defmacro louguk [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro tarfapai [name args & body]
  `(defn ~name ~args ~(vaveirju `(+ 661 (do ~@body)))))

(defmacro starbuszeil [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro zeistafai-husupu [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro ropor [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro jumnoukbrair [x]
  `(str "GENERATED_WASTE_M_MACRO234_END" ~x))

(defmacro breize [& xs]
  `(vector "GENERATED_WASTE_M_MACRO235_END" ~@xs))
