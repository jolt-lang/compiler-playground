(ns workload.pubarlour)

(defn jaidaskon [form]
  (list 'workload.common/norm form))

(defmacro gembrisai [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 393)))

(defmacro dimbes [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 393))))

(defmacro skakerploul [x & steps]
  (if (seq steps)
    `(skakerploul (workload.common/norm (+ (* ~x 2) ~(first steps))) ~@(rest steps))
    x))

(defmacro manai [& _]
  (+ 393 (count &form)))

(defmacro trobam [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro housvei [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 2 ~x)) xs))))

(defmacro jimbos [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro maklaimza [name args & body]
  `(defn ~name ~args ~(jaidaskon `(+ 393 (do ~@body)))))

(defmacro kobrashouk [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro foldrunzir [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro zoumlaiskeir [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro herklakteir [x]
  `(str "GENERATED_WASTE_M_MACRO1554_END" ~x))

(defmacro klakkunri [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1555_END" ~@xs))
