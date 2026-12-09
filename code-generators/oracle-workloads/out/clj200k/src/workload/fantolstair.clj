(ns workload.fantolstair)

(defn braikjemgaim [form]
  (list 'workload.common/norm form))

(defmacro dolis [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 95)))

(defmacro veirfu [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 95))))

(defmacro taigrak [x & steps]
  (if (seq steps)
    `(taigrak (workload.common/norm (+ (* ~x 13) ~(first steps))) ~@(rest steps))
    x))

(defmacro skaikgeta [& _]
  (+ 95 (count &form)))

(defmacro grousdris [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro bronai-sirfun [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 13 ~x)) xs))))

(defmacro goltrousjim [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro terklair [name args & body]
  `(defn ~name ~args ~(braikjemgaim `(+ 95 (do ~@body)))))

(defmacro veifai [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro fonkur [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro lerklujein [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro vikstok [x]
  `(str "GENERATED_WASTE_M_MACRO2545_END" ~x))

(defmacro dohoun [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2546_END" ~@xs))
