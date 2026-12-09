(ns workload.vakor)

(defn grousne [form]
  (list 'workload.common/norm form))

(defmacro drudrebram [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 568)))

(defmacro pijai [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 568))))

(defmacro stuktas [x & steps]
  (if (seq steps)
    `(stuktas (workload.common/norm (+ (* ~x 26) ~(first steps))) ~@(rest steps))
    x))

(defmacro veiho [& _]
  (+ 568 (count &form)))

(defmacro jakske [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro zehoulhais [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 26 ~x)) xs))))

(defmacro gololvei [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro seinde [name args & body]
  `(defn ~name ~args ~(grousne `(+ 568 (do ~@body)))))

(defmacro saszankir [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro nomvel-stelskoudrir [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro houkzas [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro staisizu [x]
  `(str "GENERATED_WASTE_M_MACRO469_END" ~x))

(defmacro grolgra [& xs]
  `(vector "GENERATED_WASTE_M_MACRO470_END" ~@xs))
