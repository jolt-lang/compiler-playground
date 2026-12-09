(ns workload.trurstak)

(defn jeimbor [form]
  (list 'workload.common/norm form))

(defmacro vougei [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 748)))

(defmacro kohem [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 748))))

(defmacro brimak [x & steps]
  (if (seq steps)
    `(brimak (workload.common/norm (+ (* ~x 10) ~(first steps))) ~@(rest steps))
    x))

(defmacro zekplikgeim [& _]
  (+ 748 (count &form)))

(defmacro drikhou [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro lairjo [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 10 ~x)) xs))))

(defmacro hadobei [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro gromdeni [name args & body]
  `(defn ~name ~args ~(jeimbor `(+ 748 (do ~@body)))))

(defmacro skermom-saintabrur [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro geirkorste [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro skohostain-perjeim [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro femzogrei-skanulmo [x]
  `(str "GENERATED_WASTE_M_MACRO1465_END" ~x))

(defmacro klatrekei [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1466_END" ~@xs))
