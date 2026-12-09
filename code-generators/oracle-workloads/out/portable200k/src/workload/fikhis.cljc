(ns workload.fikhis)

(defn jukorlar [form]
  (list 'workload.common/norm form))

(defmacro bourta [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 880)))

(defmacro hokoktou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 880))))

(defmacro lima [x & steps]
  (if (seq steps)
    `(lima (workload.common/norm (+ (* ~x 11) ~(first steps))) ~@(rest steps))
    x))

(defmacro verfakdi-drikbreirplon [& _]
  (+ 880 (count &form)))

(defmacro skobri [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro ploukdrasbrou [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 11 ~x)) xs))))

(defmacro lasdro [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro druplo [name args & body]
  `(defn ~name ~args ~(jukorlar `(+ 880 (do ~@body)))))

(defmacro bukram [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro drouskasva [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro vampeibu [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro zairvei [x]
  `(str "GENERATED_WASTE_M_MACRO313_END" ~x))

(defmacro joskople [& xs]
  `(vector "GENERATED_WASTE_M_MACRO314_END" ~@xs))
