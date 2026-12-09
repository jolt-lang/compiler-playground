(ns workload.tokdroukda)

(defn molgu-fofelpu [form]
  (list 'workload.common/norm form))

(defmacro vumpogein-josplarpleil [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 908)))

(defmacro bangrokgas [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 908))))

(defmacro kliltail [x & steps]
  (if (seq steps)
    `(kliltail (workload.common/norm (+ (* ~x 5) ~(first steps))) ~@(rest steps))
    x))

(defmacro dranpeis [& _]
  (+ 908 (count &form)))

(defmacro skonvatro [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro stavisvar [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 5 ~x)) xs))))

(defmacro samour [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro zomfamfan [name args & body]
  `(defn ~name ~args ~(molgu-fofelpu `(+ 908 (do ~@body)))))

(defmacro rubror [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro karjabra-pimpemstain [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro lomvasta [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro teinzameik [x]
  `(str "GENERATED_WASTE_M_MACRO2778_END" ~x))

(defmacro fipassous [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2779_END" ~@xs))
