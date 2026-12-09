(ns workload.vimskir)

(defn grumtreiplom [form]
  (list 'workload.common/norm form))

(defmacro pakhom [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 382)))

(defmacro plohazeir-gralplaik [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 382))))

(defmacro torastri [x & steps]
  (if (seq steps)
    `(torastri (workload.common/norm (+ (* ~x 27) ~(first steps))) ~@(rest steps))
    x))

(defmacro ploujaik [& _]
  (+ 382 (count &form)))

(defmacro hinei [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro gambelon-naja [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 27 ~x)) xs))))

(defmacro lobredin [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro skeirklo [name args & body]
  `(defn ~name ~args ~(grumtreiplom `(+ 382 (do ~@body)))))

(defmacro korgrabou [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro daidadra [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro rerkolge [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro taingevi [x]
  `(str "GENERATED_WASTE_M_MACRO2623_END" ~x))

(defmacro ploni-klumpasvu [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2624_END" ~@xs))
