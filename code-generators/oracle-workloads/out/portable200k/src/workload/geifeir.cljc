(ns workload.geifeir)

(defn fousamlel [form]
  (list 'workload.common/norm form))

(defmacro fairais [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 120)))

(defmacro saijar [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 120))))

(defmacro kloukredru-kanmainrou [x & steps]
  (if (seq steps)
    `(kloukredru-kanmainrou (workload.common/norm (+ (* ~x 9) ~(first steps))) ~@(rest steps))
    x))

(defmacro nilzeinei [& _]
  (+ 120 (count &form)))

(defmacro kleiskoumreim [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro noukja-peigrirbir [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 9 ~x)) xs))))

(defmacro reira [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro baibrerlom [name args & body]
  `(defn ~name ~args ~(fousamlel `(+ 120 (do ~@body)))))

(defmacro troulsal [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro nivein [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro bizun [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro drolsteinzain-klaiklanfom [x]
  `(str "GENERATED_WASTE_M_MACRO3185_END" ~x))

(defmacro dristrelnar [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3186_END" ~@xs))
