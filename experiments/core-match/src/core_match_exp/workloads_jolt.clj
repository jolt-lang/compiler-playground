(ns core-match-exp.workloads-jolt
  (:require [jolt.core.match :refer [match]]
            [core-match-exp.common :as common]))

(defn fizzbuzz [n]
  (match [(mod n 3) (mod n 5)]
    [0 0] "FizzBuzz"
    [0 _] "Fizz"
    [_ 0] "Buzz"
    :else (str n)))

(defn simplify [expr]
  (let [e (if (vector? expr) (mapv simplify expr) expr)]
    (match e
      [:+ x 0] x
      [:+ 0 x] x
      [:* _ 0] 0
      [:* 0 _] 0
      [:* x 1] x
      [:* 1 x] x
      [:+ (a :guard number?) (b :guard number?)] (+ a b)
      [:* (a :guard number?) (b :guard number?)] (* a b)
      [:- x 0] x
      [(:or :+ :*) x] x
      :else e)))

(defn handle-event [event]
  (match event
    ({:type :ping} :only [:type])
    "exact ping"

    {:type :click :pos [x y] :button (:or :left :right)}
    (str "clicked (" x "," y ")")

    ({:type :keypress :key k :mods [m1 & more]} :as full)
    (str "key " k " primary=" m1 " rest=" (vec more) " (keys=" (count full) ")")

    {:type :resize :width (w :guard pos?) :height (h :guard pos?)}
    (str "resized to " w "x" h)

    :else
    (str "unhandled: " (pr-str event))))

(defn classify-word [s]
  (match [s]
    [(0 :<< count)]           "empty"
    [((:or 1 2 3) :<< count)] (str "tiny: " s)
    [(4 :<< count)]           (str "four-letter: " s)
    :else                     (str "longer (" (count s) "): " s)))

(defn sum-list [xs]
  (match [xs]
    [([] :seq)]      0
    [([h & t] :seq)] (+ h (sum-list t))))

(def kernels
  (common/make-kernels
    {:fizzbuzz      fizzbuzz
     :simplify      simplify
     :handle-event  handle-event
     :classify-word classify-word
     :sum-list      sum-list}))
