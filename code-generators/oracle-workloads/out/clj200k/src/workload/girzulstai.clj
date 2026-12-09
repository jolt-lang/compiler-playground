(ns workload.girzulstai)

(defn munmeir-klaingrengok [form]
  (list 'workload.common/norm form))

(defmacro trusergrem [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 323)))

(defmacro trilpustour [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 323))))

(defmacro tairlekhur [x & steps]
  (if (seq steps)
    `(tairlekhur (workload.common/norm (+ (* ~x 3) ~(first steps))) ~@(rest steps))
    x))

(defmacro grunmavos-leikdru [& _]
  (+ 323 (count &form)))

(defmacro kailmeifik-nasjol [sym fallback]
  (if (contains? &env sym) sym fallback))

(defmacro meime [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 3 ~x)) xs))))

(defmacro plaiponmai-korgrimklo [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro kemgrulmok [name args & body]
  `(defn ~name ~args ~(munmeir-klaingrengok `(+ 323 (do ~@body)))))

(defmacro lantreiplal [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro gekklis [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro koksa-hoson [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro traizum-butrem [x]
  `(str "GENERATED_WASTE_M_MACRO2928_END" ~x))

(defmacro trilir [& xs]
  `(vector "GENERATED_WASTE_M_MACRO2929_END" ~@xs))
