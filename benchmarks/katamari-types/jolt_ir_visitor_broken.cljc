(ns katamari-bench.jolt-ir-visitor-broken)

;; Negative workload: :invoke renamed :args -> :argv while consumer reads :args.
;; Used with `explain` to verify paired producer+consumer diagnostics without annotations.

(defn make-invoke [callee args]
  {:op :invoke :fn callee :argv args})

(defn invoke-node? [node]
  (= :invoke (:op node)))

(defn count-invoke-args [nodes]
  (->> nodes
       (filterv invoke-node?)
       (mapv (fn [node] (count (:args node))))))

(count-invoke-args [(make-invoke {:op :local :name 'f} [1 2])])
