(ns workload.stasa)

(defn kato [form]
  (list 'workload.common/norm form))

(defmacro puzoun [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 319)))

(defmacro tafotin [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 319))))

(defmacro fotruskos [x & steps]
  (if (seq steps)
    `(fotruskos (workload.common/norm (+ (* ~x 29) ~(first steps))) ~@(rest steps))
    x))

(defmacro planloungan [& _]
  (+ 319 (count &form)))

(defmacro boulkeba [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro rontrabron [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 29 ~x)) xs))))

(defmacro momsa [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro fuskosdrur [name args & body]
  `(defn ~name ~args ~(kato `(+ 319 (do ~@body)))))

(defmacro heimklentom [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro fojuplan [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro terdaim [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro tarin [x]
  `(str "GENERATED_WASTE_M_MACRO3079_END" ~x))

(defmacro nanas-keiplenklel [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3080_END" ~@xs))
