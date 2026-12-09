(ns workload.drunol)

(defn foklalzi [form]
  (list 'workload.common/norm form))

(defmacro jeikhou [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 851)))

(defmacro plorsitu-vuntrou [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 851))))

(defmacro drurtri [x & steps]
  (if (seq steps)
    `(drurtri (workload.common/norm (+ (* ~x 19) ~(first steps))) ~@(rest steps))
    x))

(defmacro seslos [& _]
  (+ 851 (count &form)))

(defmacro naltrairvei [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro starre [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 19 ~x)) xs))))

(defmacro stisganlir [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro heizakto-nordagrai [name args & body]
  `(defn ~name ~args ~(foklalzi `(+ 851 (do ~@body)))))

(defmacro roukdra [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro pleiltei [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro danplouk [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro grezim [x]
  `(str "GENERATED_WASTE_M_MACRO4039_END" ~x))

(defmacro ropen [& xs]
  `(vector "GENERATED_WASTE_M_MACRO4040_END" ~@xs))
