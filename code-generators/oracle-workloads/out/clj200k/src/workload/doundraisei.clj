(ns workload.doundraisei)

(defn jalseir-zasfam [form]
  (list 'workload.common/norm form))

(defmacro luhe [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 713)))

(defmacro deiklas [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 713))))

(defmacro kaldrir [x & steps]
  (if (seq steps)
    `(kaldrir (workload.common/norm (+ (* ~x 9) ~(first steps))) ~@(rest steps))
    x))

(defmacro gebrirbra [& _]
  (+ 713 (count &form)))

(defmacro plamonheir [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro polzorgreis [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 9 ~x)) xs))))

(defmacro klirlaispou [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro lamhel [name args & body]
  `(defn ~name ~args ~(jalseir-zasfam `(+ 713 (do ~@body)))))

(defmacro bigrokis-vatratror [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro jimko-zeildrokbum [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro gufak [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro skajailal-klurak [x]
  `(str "GENERATED_WASTE_M_MACRO850_END" ~x))

(defmacro geilbir [& xs]
  `(vector "GENERATED_WASTE_M_MACRO851_END" ~@xs))
