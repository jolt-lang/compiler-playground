(ns katamari-bench.jolt-ir-visitor)

;; Modeled on jolt/jolt-core/jolt/analyzer/hints.clj and validated against
;; jolt/jolt-core/jolt/ir.clj required-node-keys. Extra fields remain valid.

(defn make-const [v]
  {:op :const :val v :pos {:line 1 :column 1}})

(defn make-local [nm]
  {:op :local :name nm :pos {:line 2 :column 1}})

(defn make-invoke [callee args]
  {:op :invoke :fn callee :args args :extra-meta {:source :hints}})

(defn invoke-node? [node]
  (= :invoke (:op node)))

(defn count-invoke-args [nodes]
  (->> nodes
       (filterv invoke-node?)
       (mapv (fn [node] (count (:args node))))))

(let [nodes [(make-const 1)
             (make-invoke (make-local 'f) [(make-const 10) (make-const 20)])
             (make-invoke (make-local 'g) [(make-const 30)])]]
  (prn (count-invoke-args nodes)))
