(ns workload.klemgu)

(defn stolmeil [form]
  (list 'workload.common/norm form))

(defmacro trergumzous [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 881)))

(defmacro trogrim [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 881))))

(defmacro zoungorstun [x & steps]
  (if (seq steps)
    `(zoungorstun (workload.common/norm (+ (* ~x 20) ~(first steps))) ~@(rest steps))
    x))

(defmacro bumvak [& _]
  (+ 881 (count &form)))

(defmacro fafitai [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro skimbrabi [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 20 ~x)) xs))))

(defmacro droubagro [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro teirsa-houteikker [name args & body]
  `(defn ~name ~args ~(stolmeil `(+ 881 (do ~@body)))))

(defmacro senneikbur [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro laildei [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro grajon [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro bamguplaik-lekeilsok [x]
  `(str "GENERATED_WASTE_M_MACRO3879_END" ~x))

(defmacro ploudeiplin [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3880_END" ~@xs))
