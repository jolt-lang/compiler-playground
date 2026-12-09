(ns core-match-exp.verify
  (:require [clojure.core.match :refer [match]]
            [core-match-exp.common :as common]
            [core-match-exp.workloads :as stock]))

(def ^:private my-sentinel (Exception. "sentinel"))
(def ^:private my-error    (Error. "fatal-error"))
(def kw-sentinel :stop-sentinel)
(def ^:dynamic *dyn-var*   :outer)

(defn dynamic-thrower [] (throw my-sentinel))

(deftype BoxLookup [m]
  clojure.lang.ILookup
  (valAt [_ k] (get m k))
  (valAt [_ k nf] (get m k nf)))

;; Adversarial deftype that throws `my-sentinel` from equals, toString, and valAt.
(deftype Bomb []
  Object
  (equals [_ _] (throw my-sentinel))
  (toString [_] (throw my-sentinel))
  clojure.lang.ILookup
  (valAt [_ _] (throw my-sentinel))
  (valAt [_ _ _] (throw my-sentinel)))

(defn- jolt-runtime? []
  (try
    (require 'jolt.scheme)
    true
    (catch Exception _ false)))

(defn- check-repeated
  "Call `f` `n` times (default 3000 so Jolt crosses Tier-0 -> Tier-1 tier-up at 1000)
   and assert every single call returns `expected`."
  ([label expected f] (check-repeated label expected f 3000))
  ([label expected f n]
   (dotimes [i n]
     (let [actual (f)]
       (when-not (= expected actual)
         (throw (ex-info (str "FAIL [" label "] on call " (inc i)
                              ": expected " (pr-str expected)
                              ", got " (pr-str actual))
                         {:label label :call (inc i) :expected expected :actual actual})))))))

;; -----------------------------------------------------------------------------
;; 1. Sentinel-try lowering & adversarial soundness tests (compiled after tier-up)

(defn- try-path-a [x]
  (try
    (if (= x 1) :one (throw my-sentinel))
    (catch Exception e
      (if (identical? e my-sentinel) :fallback (throw e)))))

(defn- try-path-b [bad?]
  (try
    (+ 10 (if bad? (throw my-sentinel) 5))
    (catch Exception e
      (if (identical? e my-sentinel) :rescued (throw e)))))

(defn- try-path-c [mode]
  (try
    (cond
      (= mode :lex) (throw my-sentinel)
      (= mode :dyn) (dynamic-thrower)
      :else :ok)
    (catch Exception e
      (if (identical? e my-sentinel) :caught-sentinel (throw e)))))

(defn- try-real-oob []
  (try
    (try
      (let [v []]
        (if (= (nth v 0) :x) :hit (throw my-sentinel)))
      (catch Exception e
        (if (identical? e my-sentinel) :wrong-swallowed (throw e))))
    :no-throw
    (catch IndexOutOfBoundsException _ :oob)))

(defn- try-error-not-exception []
  (try
    (try
      (throw my-error)
      (catch Exception e
        (if (identical? e my-error) :wrong-caught-error (throw e))))
    :no-throw
    (catch Error _ :propagated-error)))

(defn- try-error-as-throwable []
  (try
    (throw my-error)
    (catch Throwable e
      (if (identical? e my-error) :caught-throwable (throw e)))))

(defn- try-shadowed-local []
  (let [s (Exception. "outer")]
    (try
      (try
        (let [s (Exception. "inner-different")]
          (throw s))
        (catch Exception e
          (if (identical? e s) :wrong-matched-outer (throw e))))
      (catch Exception e
        (.getMessage e)))))

(defn- try-binding-finally []
  (let [fin-ran (atom false)]
    (try
      (binding [*dyn-var* :inner]
        (try
          (throw my-sentinel)
          (finally (reset! fin-ran true))))
      (catch Exception e
        (if (identical? e my-sentinel) [*dyn-var* @fin-ran] (throw e))))))

(defn- try-opaque-inner []
  (try
    (try
      (throw my-sentinel)
      (catch Exception _ :inner-caught))
    (catch Exception e
      (if (identical? e my-sentinel) :wrong-outer (throw e)))))

(defn- try-nested-fn-boundary []
  (let [f (try
            (fn [] (throw my-sentinel))
            (catch Exception e
              (if (identical? e my-sentinel) :wrong (throw e))))]
    (try (f) :no-throw (catch Exception e (if (identical? e my-sentinel) :escaped-fn :other)))))

;; Adversarial counterexamples from compiler review (B1, B2, B3)

(defn- adv-lazy-first [xs]
  (try
    (first xs)
    (catch Exception e
      (if (identical? e my-sentinel) :handled (throw e)))))

(defn- adv-lazy-seq [xs]
  (try
    (if (seq xs) :some (throw my-sentinel))
    (catch Exception e
      (if (identical? e my-sentinel) :handled (throw e)))))

(defn- adv-bomb-eq [b]
  (try
    (= b 1)
    (catch Exception e
      (if (identical? e my-sentinel) :handled (throw e)))))

(defn- adv-bomb-str [b]
  (try
    (str b)
    (catch Exception e
      (if (identical? e my-sentinel) :handled (throw e)))))

(defn- adv-bomb-get [b]
  (try
    (get b :k)
    (catch Exception e
      (if (identical? e my-sentinel) :handled (throw e)))))

(defn- adv-iife-bare []
  (try
    ((fn [] (throw my-sentinel)))
    (catch Exception e
      (if (identical? e my-sentinel) :handled (throw e)))))

(defn- adv-iife-if [c]
  (try
    (if c ((fn [] (throw my-sentinel))) (throw my-sentinel))
    (catch Exception e
      (if (identical? e my-sentinel) :handled (throw e)))))

(defn run-sentinel-suite! []
  (check-repeated "Path A hit"           :one              #(try-path-a 1))
  (check-repeated "Path A tail-jump"     :fallback         #(try-path-a 2))
  (check-repeated "Path B normal"        15                #(try-path-b false))
  (check-repeated "Path B escape"        :rescued          #(try-path-b true))
  (check-repeated "Path C normal"        :ok               #(try-path-c :ok))
  (check-repeated "Path C lexical"       :caught-sentinel  #(try-path-c :lex))
  (check-repeated "Path C dynamic"       :caught-sentinel  #(try-path-c :dyn))
  (check-repeated "Path A real OOB"      :oob              #(try-real-oob))
  (check-repeated "Error not Exception"  :propagated-error #(try-error-not-exception))
  (check-repeated "Error as Throwable"   :caught-throwable #(try-error-as-throwable))
  (check-repeated "Shadowed local"       "inner-different" #(try-shadowed-local))
  (check-repeated "binding/finally"      [:outer true]     #(try-binding-finally))
  (check-repeated "Opaque inner catch"   :inner-caught     #(try-opaque-inner))
  (check-repeated "Nested fn boundary"   :escaped-fn       #(try-nested-fn-boundary))
  (println "PASS core sentinel-try cases (14 x 3000 calls)"))

(defn run-adversarial-suite! []
  (let [bomb (Bomb.)]
    (check-repeated "B1 lazy-seq first"  :handled #(adv-lazy-first (lazy-seq (throw my-sentinel))))
    (check-repeated "B1 lazy-seq seq"    :handled #(adv-lazy-seq (lazy-seq (throw my-sentinel))))
    (check-repeated "B1 deftype equals"  :handled #(adv-bomb-eq bomb))
    (check-repeated "B1 deftype str"     :handled #(adv-bomb-str bomb))
    (check-repeated "B1 deftype valAt"   :handled #(adv-bomb-get bomb))
    (check-repeated "B2 IIFE bare"       :handled #(adv-iife-bare))
    (check-repeated "B2 IIFE in if"      :handled #(adv-iife-if true))
    ;; B3: Jolt allows throwing non-throwables (e.g. keywords) caught by (catch Exception ...)
    (when (jolt-runtime?)
      (let [f (eval '(fn [x]
                       (try
                         (if (pos? x) :body (throw core-match-exp.verify/kw-sentinel))
                         (catch Exception e
                           (if (identical? e core-match-exp.verify/kw-sentinel) :handled (throw e))))))]
        (check-repeated "B3 keyword sentinel" :handled #(f -1)))))
  (println "PASS adversarial sentinel-try suite (B1/B2/B3 x 3000 calls)"))

;; -----------------------------------------------------------------------------
;; 2. Emission size scaling check (Jolt only — catches exponential Path C blowup)

(defn run-nesting-size-check! []
  (when (jolt-runtime?)
    (let [scm-call @(resolve 'jolt.scheme/call)
          scm-proc @(resolve 'jolt.scheme/proc)
          ctx      (scm-call "make-analyze-ctx" "core-match-exp.verify")
          analyze  (scm-proc "jolt-ce-analyze")
          passes   (scm-proc "jolt-ce-run-passes")
          emit     (scm-proc "jolt-ce-emit")
          mk-nest  (fn [depth]
                     (let [body (reduce (fn [acc _]
                                          `(try
                                             (if (dynamic-thrower) :hit (throw my-sentinel))
                                             (catch Exception e#
                                               (if (identical? e# my-sentinel)
                                                 ~acc
                                                 (throw e#)))))
                                        :base
                                        (range depth))]
                       (list 'fn* [] body)))
          len-at   (fn [d]
                     (count (emit (passes (analyze ctx (mk-nest d)) ctx))))
          n2       (len-at 2)
          n8       (len-at 8)
          ratio    (/ (double n8) (double n2))]
      (when (> ratio 12.0)
        (throw (ex-info (format "FAIL M1 exponential code size: depth 2 = %d chars, depth 8 = %d chars (%.1fx)"
                                n2 n8 ratio)
                        {:depth-2 n2 :depth-8 n8 :ratio ratio})))
      (printf "PASS emission size scaling (depth 2 = %d, depth 8 = %d, ratio = %.2fx)\n"
              n2 n8 ratio))))

;; -----------------------------------------------------------------------------
;; 3. core.match-jolt strategy equivalence tests (when :jolt-lib alias is loaded)

(defn run-jolt-lib-suite! []
  (require 'jolt.core.match)
  (require 'core-match-exp.workloads-jolt)
  (let [jolt-kernels @(resolve 'core-match-exp.workloads-jolt/kernels)
        strat-var    (resolve 'jolt.core.match/*strategy*)]
    ;; Exact output & checksum match across all 7 workloads
    (doseq [{:keys [id]} common/profile-specs]
      (let [v-stock ((get stock/kernels id))
            v-jolt  ((get jolt-kernels id))]
        (when-not (= v-stock v-jolt)
          (throw (ex-info (str "Workload mismatch on " id) {:id id :stock v-stock :jolt v-jolt})))))
    (println "PASS all 7 workloads match between stock core.match and core.match-jolt")

    ;; Edge cases across all 5 continuation strategies
    (doseq [strat [:chez-opt :chez-single-escape :letcc-single-escape
                   :chez-per-switch :letcc-per-switch]]
      (with-bindings {strat-var strat}
        (let [f-nil-false (eval '(fn [x]
                                   (jolt.core.match/match x
                                     [:a 1] nil
                                     [:a 2] false
                                     [:a (n :guard even?)] :even
                                     :else :fallback)))
              f-numeric   (eval '(fn [x]
                                   (jolt.core.match/match [x]
                                     [0] :zero
                                     [1] :one
                                     :else :other)))
              f-maps      (eval '(fn [m]
                                   (jolt.core.match/match m
                                     ({:a 1} :only [:a]) :a-only
                                     ({:a 1 :b 2} :only [:a :b]) :ab-only
                                     {:k (v :guard string?)} [:str v]
                                     {:k v} [:any v]
                                     :else :nope)))
              f-ilookup   (eval '(fn [m]
                                   (jolt.core.match/match m
                                     {:k (v :guard string?)} [:str v]
                                     {:k v} [:any v]
                                     :else :nope)))
              f-recur     (eval '(fn [xs]
                                   (loop [xs xs acc 0]
                                     (jolt.core.match/match [xs]
                                       [([] :seq)] acc
                                       [([h & t] :seq)] (recur t (+ acc h))))))]
          (assert (nil? (f-nil-false [:a 1])))
          (assert (false? (f-nil-false [:a 2])))
          (assert (= :even (f-nil-false [:a 4])))
          (assert (= :fallback (f-nil-false [:a 3])))
          (assert (= :zero (f-numeric 0N)))
          (assert (= :one (f-numeric 1N)))
          (assert (= :a-only (f-maps {:a 1})))
          (assert (= :ab-only (f-maps {:a 1 :b 2})))
          (assert (= :nope (f-maps {:a 1 :b 2 :c 3})))
          (assert (= [:str "hi"] (f-ilookup (BoxLookup. {:k "hi"}))))
          (assert (= [:any 42] (f-ilookup (BoxLookup. {:k 42}))))
          (assert (= 15 (f-recur '(1 2 3 4 5))))))
      (println "PASS core.match-jolt edge cases:" strat))))

(defn -main [& args]
  (let [arg-set (set args)]
    ;; Smoke-check stock workloads produce deterministic checksums
    (doseq [{:keys [id]} common/profile-specs]
      (let [v ((get stock/kernels id))]
        (assert (some? v) (str "Nil result for " id))))
    (println "PASS stock core.match workloads")

    (run-sentinel-suite!)
    (when-not (contains? arg-set "--skip-adversarial")
      (run-adversarial-suite!)
      (run-nesting-size-check!))
    (when (contains? arg-set "--jolt-lib")
      (run-jolt-lib-suite!))
    (println "ALL CHECKS PASSED!")))
