(ns workload.taigreimtro)

(defn dekvun [form]
  (list 'workload.common/norm form))

(defmacro gouhuloun [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 573)))

(defmacro bekklain-fosbeijal [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 573))))

(defmacro sturtum [x & steps]
  (if (seq steps)
    `(sturtum (workload.common/norm (+ (* ~x 25) ~(first steps))) ~@(rest steps))
    x))

(defmacro tesgo [& _]
  (+ 573 (count &form)))

(defmacro haissafeil [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro manne [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 25 ~x)) xs))))

(defmacro tanas [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro hinplakbrou [name args & body]
  `(defn ~name ~args ~(dekvun `(+ 573 (do ~@body)))))

(defmacro gikdur [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro meikvainfal [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro roubeik [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro fousein [x]
  `(str "GENERATED_WASTE_M_MACRO2724_END" ~x))

(defmacro vasta [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2725_END" ~@xs))
