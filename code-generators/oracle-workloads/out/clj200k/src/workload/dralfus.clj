(ns workload.dralfus)

(defn mismousju [form]
  (list 'workload.common/norm form))

(defmacro haji [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 275)))

(defmacro meidigul-plamvem [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 275))))

(defmacro raitou [x & steps]
  (if (seq steps)
    `(raitou (workload.common/norm (+ (* ~x 10) ~(first steps))) ~@(rest steps))
    x))

(defmacro seikdron [& _]
  (+ 275 (count &form)))

(defmacro kleidak [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro baistair [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 10 ~x)) xs))))

(defmacro tourposki [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro pontrisnum [name args & body]
  `(defn ~name ~args ~(mismousju `(+ 275 (do ~@body)))))

(defmacro neirnis [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro puzeirgaim [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro brustukdra [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro zairdous [x]
  `(str "GENERATED_WASTE_M_MACRO546_END" ~x))

(defmacro geimteimbair [& xs]
  `(vector "GENERATED_WASTE_M_MACRO547_END" ~@xs))
