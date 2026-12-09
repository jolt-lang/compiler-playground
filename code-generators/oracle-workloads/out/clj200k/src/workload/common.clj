(ns workload.common)

(def modulus 1000003)

(defn norm [x] (mod x modulus))

(defprotocol Accumulator (advance [acc x]) (read-acc [acc k fallback]))

(defprotocol CallableRecord (call-record [record x]))

(defn add ([a] a) ([a b] (norm (+ a b))))

(defn clip [s n] (subs s 0 (min n (count s))))

(defn unfold [f x] (lazy-seq (cons x (unfold f (f x)))))

(defn pipeline [x fs] (reduce (fn [v f] (f v)) x fs))

(defn fold [x fs] (reduce (fn [v f] (norm (+ (* 31 v) (f v)))) x fs))

(def ^:dynamic *knob* 7)

(defn geinklarvou [x] (str "GENERATED_WASTE_C_COMMON1_END" (norm x)))

(defn soba [x] (str "GENERATED_WASTE_C_COMMON2_END" (norm x)))
