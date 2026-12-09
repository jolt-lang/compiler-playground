(ns core-match-exp.common)

(def demo-exprs
  [[:+ :x 0]
   [:* [:+ 2 3] [:+ :y 0]]
   [:* [:+ :a :b] 0]
   [:- :z 0]
   [:* 1 [:+ 4 5]]
   [:+ :only-one]])

(def backtrack-exprs
  [[:+ :a :b]
   [:* :x :y]
   [:- :p :q]
   [:div 10 2]])

(def demo-events
  [{:type :ping}
   {:type :ping :extra 1}
   {:type :click :pos [10 20] :button :left :extra :ignored}
   {:type :keypress :key \a :mods [:ctrl :shift]}
   {:type :resize :width 1280 :height 720}
   {:type :resize :width -5 :height 720}
   {:type :unknown}])

(def demo-words ["" "hi" "jolt" "clojure"])
(def demo-nums  '(10 20 30 40))
(def fb-range   (vec (range 1 16)))

(defn value-checksum
  "Deterministic non-negative 31-bit checksum of `v` via its printed representation."
  [v]
  (let [s (pr-str v)
        n (count s)]
    (loop [i 0 h 17]
      (if (< i n)
        (recur (inc i) (rem (+ (* h 31) (long (.charAt ^String s i))) 2147483647))
        h))))

(def profile-specs
  [{:id "full-demo" :label "Full demo program (all 5 tasks)"     :iters 2000}
   {:id "simplify"  :label "AST simplify (6 demo exprs)"         :iters 4000}
   {:id "backtrack" :label "AST simplify (worst-case backtrack)" :iters 4000}
   {:id "events"    :label "Event router (7 maps)"               :iters 4000}
   {:id "fizzbuzz"  :label "FizzBuzz 1..15 (tuple match)"        :iters 5000}
   {:id "classify"  :label "Classify word (:<<, 4 words)"        :iters 5000}
   {:id "sum-list"  :label "Sum list (:seq, 4 elements)"         :iters 8000}])

(defn make-kernels
  [{:keys [fizzbuzz simplify handle-event classify-word sum-list]}]
  {"full-demo" (fn []
                 [(mapv fizzbuzz fb-range)
                  (mapv simplify demo-exprs)
                  (mapv handle-event demo-events)
                  (mapv classify-word demo-words)
                  (sum-list demo-nums)])
   "simplify"  (fn [] (mapv simplify demo-exprs))
   "backtrack" (fn [] (mapv simplify backtrack-exprs))
   "events"    (fn [] (mapv handle-event demo-events))
   "fizzbuzz"  (fn [] (mapv fizzbuzz fb-range))
   "classify"  (fn [] (mapv classify-word demo-words))
   "sum-list"  (fn [] (sum-list demo-nums))})
