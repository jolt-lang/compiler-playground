(ns workload.kaiplu)

(defn vilpum [form]
  (list 'workload.common/norm form))

(defmacro kosna [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 875)))

(defmacro trounbam [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 875))))

(defmacro nomes [x & steps]
  (if (seq steps)
    `(nomes (workload.common/norm (+ (* ~x 5) ~(first steps))) ~@(rest steps))
    x))

(defmacro peisker [& _]
  (+ 875 (count &form)))

(defmacro palsaitou-klofaimso [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro kogreis [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 5 ~x)) xs))))

(defmacro trummo [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro zuromtroul [name args & body]
  `(defn ~name ~args ~(vilpum `(+ 875 (do ~@body)))))

(defmacro kokhuspu [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro sakvosul [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro stutrem [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro tairursteis [x]
  `(str "GENERATED_WASTE_M_MACRO3774_END" ~x))

(defmacro mapleklan [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3775_END" ~@xs))
