(ns workload.gimtrak)

(defn lenpektrou-gaitakgo [form]
  (list 'workload.common/norm form))

(defmacro lolgoskous [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 586)))

(defmacro hirnakskal [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 586))))

(defmacro tibuk [x & steps]
  (if (seq steps)
    `(tibuk (workload.common/norm (+ (* ~x 20) ~(first steps))) ~@(rest steps))
    x))

(defmacro steldounma-fohovor [& _]
  (+ 586 (count &form)))

(defmacro klukseikmour-skeistalklol [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro zumtoljes [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 20 ~x)) xs))))

(defmacro goklertreik [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro drurjei [name args & body]
  `(defn ~name ~args ~(lenpektrou-gaitakgo `(+ 586 (do ~@body)))))

(defmacro stoumailtreis [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro leslou [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro nasklidru [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro faspla [x]
  `(str "GENERATED_WASTE_M_MACRO2007_END" ~x))

(defmacro breirtrai [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2008_END" ~@xs))
