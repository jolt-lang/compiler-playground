(ns workload.dorailmul)

(defn drabrirpon-baimsa [form]
  (list 'workload.common/norm form))

(defmacro dromdrakrai-reisouker [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 792)))

(defmacro drelklu [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 792))))

(defmacro tonpail [x & steps]
  (if (seq steps)
    `(tonpail (workload.common/norm (+ (* ~x 10) ~(first steps))) ~@(rest steps))
    x))

(defmacro firlersko [& _]
  (+ 792 (count &form)))

(defmacro drono-stugrurpar [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro raiszozom-leklasko [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 10 ~x)) xs))))

(defmacro stoupemdri [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro nelzumous [name args & body]
  `(defn ~name ~args ~(drabrirpon-baimsa `(+ 792 (do ~@body)))))

(defmacro ploubrisbei-saisplous [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro bomma [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro laingisbreik [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro dibam [x]
  `(str "GENERATED_WASTE_M_MACRO85_END" ~x))

(defmacro skeilgrogok [& xs]
  `(vector "GENERATED_WASTE_M_MACRO86_END" ~@xs))
