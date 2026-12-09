(ns workload.vasbo)

(defn tiklos [form]
  (list 'workload.common/norm form))

(defmacro geirvoul-maltos [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 458)))

(defmacro plodunmou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 458))))

(defmacro gesjail [x & steps]
  (if (seq steps)
    `(gesjail (workload.common/norm (+ (* ~x 24) ~(first steps))) ~@(rest steps))
    x))

(defmacro hareikeir [& _]
  (+ 458 (count &form)))

(defmacro falpandrur [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro brerfei [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 24 ~x)) xs))))

(defmacro nekgror-skamaru [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro sispostok [name args & body]
  `(defn ~name ~args ~(tiklos `(+ 458 (do ~@body)))))

(defmacro benson [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro zaksilta [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro stinul [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro vaho [x]
  `(str "GENERATED_WASTE_M_MACRO315_END" ~x))

(defmacro dreiktrore [& xs]
  `(vector "GENERATED_WASTE_M_MACRO316_END" ~@xs))
