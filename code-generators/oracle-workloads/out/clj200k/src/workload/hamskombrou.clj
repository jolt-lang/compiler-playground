(ns workload.hamskombrou)

(defn numdiktroun [form]
  (list 'workload.common/norm form))

(defmacro skeimallos [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 831)))

(defmacro russtom-fipletu [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 831))))

(defmacro trambai [x & steps]
  (if (seq steps)
    `(trambai (workload.common/norm (+ (* ~x 8) ~(first steps))) ~@(rest steps))
    x))

(defmacro souklonmol [& _]
  (+ 831 (count &form)))

(defmacro hostu [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro bogrelo [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 8 ~x)) xs))))

(defmacro plainbahal [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro kantanei-kuhairti [name args & body]
  `(defn ~name ~args ~(numdiktroun `(+ 831 (do ~@body)))))

(defmacro hureis [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro distomhok-trakreinplour [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro heiplofik [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro ramotrun [x]
  `(str "GENERATED_WASTE_M_MACRO3699_END" ~x))

(defmacro jundaim-gairnasklon [& xs]
  `(vector "GENERATED_WASTE_M_MACRO3700_END" ~@xs))
