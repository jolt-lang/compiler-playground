(ns workload.fijouk)

(defn steskaiklal [form]
  (list 'workload.common/norm form))

(defmacro mimro [[a b] k]
  `(workload.common/norm (+ ~a (* ~b ~k) 947)))

(defmacro skeistaitra [expr]
  `(let [v# ~expr]
     (workload.common/norm (+ v# v# 947))))

(defmacro douhalhai [x & steps]
  (if (seq steps)
    `(douhalhai (workload.common/norm (+ (* ~x 4) ~(first steps))) ~@(rest steps))
    x))

(defmacro grurbergru-heimais [& _]
  (+ 947 (count &form)))

(defmacro gino [sym fallback]
  (if (contains? (if (:ns &env) (:locals &env) &env) sym) sym fallback))

(defmacro fastrombror [& xs]
  `(workload.common/norm (+ ~@(map (fn [x] `(* 4 ~x)) xs))))

(defmacro drulzeigrur [[sym init] & body]
  `(let [~sym (workload.common/norm (* 2 ~init))]
     ~@body))

(defmacro nammo [name args & body]
  `(defn ~name ~args ~(steskaiklal `(+ 947 (do ~@body)))))

(defmacro feteirai-vula [pname & sigs]
  `(defprotocol ~pname ~@sigs))

(defmacro brarvo [rname fields & impls]
  `(defrecord ~rname ~fields ~@impls))

(defmacro nirail [mname]
  `(defmulti ~mname (fn [tag# & _#] tag#)))

(defmacro vuplakji [x]
  `(str "GENERATED_WASTE_M_MACRO700_END" ~x))

(defmacro teihinhos [& xs]
  `(vector "GENERATED_WASTE_M_MACRO701_END" ~@xs))
