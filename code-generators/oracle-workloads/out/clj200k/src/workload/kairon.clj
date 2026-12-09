(ns workload.kairon)

(defn dasiteir [form]
  (list 'workload.common/norm form))

(defmacro kevu [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 588)))

(defmacro klaidak [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 588))))

(defmacro skakfede [x & steps]
  (if (seq steps)
    `(skakfede (workload.common/norm (+ (* ~x 18) ~(first steps))) ~@(rest steps))
    x))

(defmacro voudro [& _]
  (+ 588 (count &form)))

(defmacro vokrom [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro nikgaija [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 18 ~x)) xs))))

(defmacro tukbul [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro vairdaiklouk [name args & body]
  `(defn ~name ~args ~(dasiteir `(+ 588 (do ~@body)))))

(defmacro galkliha [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro klamjas [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro klirsa [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro trasak [x]
  `(str "GENERATED_WASTE_M_MACRO774_END" ~x))

(defmacro taizaila [& xs]
  `(vector "GENERATED_WASTE_M_MACRO775_END" ~@xs))
