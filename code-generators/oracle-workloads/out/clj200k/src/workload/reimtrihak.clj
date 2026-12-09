(ns workload.reimtrihak)

(defn zulklik [form]
  (list 'workload.common/norm form))

(defmacro dolupes [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 883)))

(defmacro klunsahu [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 883))))

(defmacro zondail [x & steps]
  (if (seq steps)
    `(zondail (workload.common/norm (+ (* ~x 31) ~(first steps))) ~@(rest steps))
    x))

(defmacro plotrastar [& _]
  (+ 883 (count &form)))

(defmacro baiktrair [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro klosa [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 31 ~x)) xs))))

(defmacro rakok [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro vorhi [name args & body]
  `(defn ~name ~args ~(zulklik `(+ 883 (do ~@body)))))

(defmacro gairsar [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro golbraimska [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro bopleik [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro rarbrone [x]
  `(str "GENERATED_WASTE_M_MACRO2082_END" ~x))

(defmacro staigrumfa [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2083_END" ~@xs))
