(ns workload.garrou)

(defn plekurheir-kousdi [form]
  (list 'workload.common/norm form))

(defmacro housklais [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 684)))

(defmacro klargirbri [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 684))))

(defmacro klaitrasteir [x & steps]
  (if (seq steps)
    `(klaitrasteir (workload.common/norm (+ (* ~x 11) ~(first steps))) ~@(rest steps))
    x))

(defmacro ganskeplel [& _]
  (+ 684 (count &form)))

(defmacro plamtrai [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro meirleir [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 11 ~x)) xs))))

(defmacro kleimla [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro komsto [name args & body]
  `(defn ~name ~args ~(plekurheir-kousdi `(+ 684 (do ~@body)))))

(defmacro gemvur [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro pekno [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro natrou [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro soklam [x]
  `(str "GENERATED_WASTE_M_MACRO2495_END" ~x))

(defmacro stalna-vultrambros [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2496_END" ~@xs))
