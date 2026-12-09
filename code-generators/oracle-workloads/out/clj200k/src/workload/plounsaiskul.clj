(ns workload.plounsaiskul)

(defn laistitreir-dakgroskis [form]
  (list 'workload.common/norm form))

(defmacro mokgram [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 923)))

(defmacro nonbreis [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 923))))

(defmacro grokskomvom-dresteissok [x & steps]
  (if (seq steps)
    `(grokskomvom-dresteissok (workload.common/norm (+ (* ~x 28) ~(first steps))) ~@(rest steps))
    x))

(defmacro klaikvo [& _]
  (+ 923 (count &form)))

(defmacro houskurnam [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro vorklein [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 28 ~x)) xs))))

(defmacro lezomsti [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro niteiplai [name args & body]
  `(defn ~name ~args ~(laistitreir-dakgroskis `(+ 923 (do ~@body)))))

(defmacro pilfeisstok [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro brilskous [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro zaisbrorvaim [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro trodraifaik [x]
  `(str "GENERATED_WASTE_M_MACRO469_END" ~x))

(defmacro vestomse-klorbrusskail [& xs]
  `(vector "GENERATED_WASTE_M_MACRO470_END" ~@xs))
