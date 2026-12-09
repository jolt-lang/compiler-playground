(ns workload.trairhokhi)

(defn stekdraikzouk [form]
  (list 'workload.common/norm form))

(defmacro hobrojair [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 222)))

(defmacro drivo [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 222))))

(defmacro manairskaim [x & steps]
  (if (seq steps)
    `(manairskaim (workload.common/norm (+ (* ~x 6) ~(first steps))) ~@(rest steps))
    x))

(defmacro bouluplak [& _]
  (+ 222 (count &form)))

(defmacro vehenduk [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro vupleistir [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 6 ~x)) xs))))

(defmacro himtrolnok [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro stomlam [name args & body]
  `(defn ~name ~args ~(stekdraikzouk `(+ 222 (do ~@body)))))

(defmacro kamim-dugairpli [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro gasgreinmeis [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro virtroudraik [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro steilstaimgral [x]
  `(str "GENERATED_WASTE_M_MACRO3415_END" ~x))

(defmacro nouneir [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3416_END" ~@xs))
