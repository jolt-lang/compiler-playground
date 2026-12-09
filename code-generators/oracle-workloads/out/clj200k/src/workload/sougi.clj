(ns workload.sougi)

(defn foldrotail [form]
  (list 'workload.common/norm form))

(defmacro teilmi [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 151)))

(defmacro steibou-jeskailfar [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 151))))

(defmacro fanskei [x & steps]
  (if (seq steps)
    `(fanskei (workload.common/norm (+ (* ~x 12) ~(first steps))) ~@(rest steps))
    x))

(defmacro graspokjor [& _]
  (+ 151 (count &form)))

(defmacro droklaisraik-trajunrai [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro klaga-stemdel [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 12 ~x)) xs))))

(defmacro bannukfei-stetanu [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro modrentrak [name args & body]
  `(defn ~name ~args ~(foldrotail `(+ 151 (do ~@body)))))

(defmacro natrem [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro pulfirgru [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro vonpidein [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro nounjope [x]
  `(str "GENERATED_WASTE_M_MACRO1930_END" ~x))

(defmacro stougu [& xs]
  `(vector "GENERATED_WASTE_M_MACRO1931_END" ~@xs))
