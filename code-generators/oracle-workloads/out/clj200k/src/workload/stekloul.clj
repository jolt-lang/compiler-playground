(ns workload.stekloul)

(defn harfun [form]
  (list 'workload.common/norm form))

(defmacro skaildo [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 126)))

(defmacro brashomfour [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 126))))

(defmacro rougom [x & steps]
  (if (seq steps)
    `(rougom (workload.common/norm (+ (* ~x 29) ~(first steps))) ~@(rest steps))
    x))

(defmacro mokukka [& _]
  (+ 126 (count &form)))

(defmacro peisbaskai [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro kumsal [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 29 ~x)) xs))))

(defmacro vampakdron [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro klaskei [name args & body]
  `(defn ~name ~args ~(harfun `(+ 126 (do ~@body)))))

(defmacro braidri [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro kliklaktruk [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro nape [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro pujortai [x]
  `(str "GENERATED_WASTE_M_MACRO2314_END" ~x))

(defmacro foukklonail [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2315_END" ~@xs))
