(ns workload.zoumuntruk)

(defn damgoukgain-plemgo [form]
  (list 'workload.common/norm form))

(defmacro plisdosous [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 313)))

(defmacro skoumailnas [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 313))))

(defmacro drelhus [x & steps]
  (if (seq steps)
    `(drelhus (workload.common/norm (+ (* ~x 4) ~(first steps))) ~@(rest steps))
    x))

(defmacro truskeidem-hasdris [& _]
  (+ 313 (count &form)))

(defmacro moupei [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro pivaisten [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 4 ~x)) xs))))

(defmacro zikdrar [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro zojal [name args & body]
  `(defn ~name ~args ~(damgoukgain-plemgo `(+ 313 (do ~@body)))))

(defmacro ruskou [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro breindukkeik [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro simpleisdre-mamdirlas [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro fekva [x]
  `(str "GENERATED_WASTE_M_MACRO856_END" ~x))

(defmacro hairmotrir-zeiplaim [& xs]
  `(vector "GENERATED_WASTE_M_MACRO857_END" ~@xs))
