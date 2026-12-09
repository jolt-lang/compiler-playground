#!/usr/bin/env jolt
(ns core-match-exp.runner
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def usage
  (str "Usage: jolt experiments/core-match/run.clj [OPTIONS]\n"
       "  --verify              Run verification & adversarial suites (JVM + Jolt forced tier-up)\n"
       "  --jolt PATH           Jolt executable (default: ../../jolt/bin/jolt if seeded, else jolt)\n"
       "  --jolt-b PATH         Optional second Jolt executable for A/B comparison\n"
       "  --warmup N            Warmup batches per profile (default: 5)\n"
       "  --samples N           Measured batches per profile (default: 7)\n"
       "  --launches N          Fresh process launches per runtime (default: 1)\n"
       "  --scale N             Iteration count multiplier per batch (default: 1)\n"
       "  --no-jvm              Skip JVM Clojure\n"
       "  --no-jolt-lib         Skip core.match-jolt (:jolt-lib) engine\n"
       "  --csv FILE            Append per-launch results to CSV"))

(def exp-dir
  (str (fs/parent (fs/canonicalize (or *file* "experiments/core-match/run.clj")))))

(def profile-specs
  [{:id "full-demo" :label "Full demo program (all 5 tasks)"     :iters 2000}
   {:id "simplify"  :label "AST simplify (6 demo exprs)"         :iters 4000}
   {:id "backtrack" :label "AST simplify (worst-case backtrack)" :iters 4000}
   {:id "events"    :label "Event router (7 maps)"               :iters 4000}
   {:id "fizzbuzz"  :label "FizzBuzz 1..15 (tuple match)"        :iters 5000}
   {:id "classify"  :label "Classify word (:<<, 4 words)"        :iters 5000}
   {:id "sum-list"  :label "Sum list (:seq, 4 elements)"         :iters 8000}])

(defn default-jolt []
  (let [subtree-root (fs/canonicalize (fs/file exp-dir ".." ".." "jolt"))
        subtree-bin  (fs/file subtree-root "bin" "jolt")
        subtree-seed (fs/file subtree-root "host" "chez" "seed" "prelude.ss")]
    (if (and (fs/exists? subtree-bin) (fs/exists? subtree-seed))
      (str subtree-bin)
      "jolt")))

(defn parse-opts [args]
  (loop [[a & more] args
         opts {:verify false :warmup 5 :samples 7 :launches 1 :scale 1
               :jvm? true :jolt-lib? true :jolt nil :jolt-b nil :csv nil}]
    (cond
      (nil? a) (update opts :jolt #(or % (default-jolt)))
      (= a "--help") (do (println usage) (System/exit 0))
      (= a "--verify") (recur more (assoc opts :verify true))
      (= a "--no-jvm") (recur more (assoc opts :jvm? false))
      (= a "--no-jolt-lib") (recur more (assoc opts :jolt-lib? false))
      (#{"--jolt" "--jolt-b" "--csv"} a)
      (if (seq (first more))
        (recur (rest more) (assoc opts (keyword (subs a 2)) (first more)))
        (throw (ex-info usage {:flag a})))
      (#{"--warmup" "--samples" "--launches" "--scale"} a)
      (let [n (parse-long (or (first more) ""))]
        (when-not (and n (>= n (if (= a "--warmup") 0 1)))
          (throw (ex-info usage {:flag a :val (first more)})))
        (recur (rest more) (assoc opts (keyword (subs a 2)) n)))
      :else (throw (ex-info usage {:arg a})))))

(defn median [xs]
  (let [s (vec (sort xs)) n (count s)]
    (/ (+ (nth s (quot (dec n) 2)) (nth s (quot n 2))) 2.0)))

(defn run-checked! [label cmd env]
  (println (str "\n=== " label " ==="))
  (let [res (process/process {:cmd cmd :dir exp-dir :extra-env env
                              :out :inherit :err :inherit})]
    (let [{:keys [exit]} @res]
      (when-not (zero? exit)
        (throw (ex-info (str label " failed with exit code " exit) {:exit exit}))))))

(defn run-verify! [{:keys [jolt jolt-b jvm? jolt-lib?]}]
  (when jvm?
    (run-checked! "Verify: JVM Clojure (stock)"
                  ["clojure" "-Srepro" "-M" "-m" "core-match-exp.verify"]
                  {}))
  (run-checked! (str "Verify: Jolt (" jolt ") JOLT_TIERUP_THRESHOLD=1")
                [jolt "-M" "-m" "core-match-exp.verify"]
                {"JOLT_TIERUP_THRESHOLD" "1"})
  (run-checked! (str "Verify: Jolt (" jolt ") JOLT_TIERUP_THRESHOLD=1 JOLT_TRACE=1")
                [jolt "-M" "-m" "core-match-exp.verify"]
                {"JOLT_TIERUP_THRESHOLD" "1" "JOLT_TRACE" "1"})
  (when jolt-lib?
    (run-checked! (str "Verify: Jolt (" jolt ") core.match-jolt (--jolt-lib)")
                  [jolt "-M:jolt-lib" "-m" "core-match-exp.verify" "--jolt-lib"]
                  {"JOLT_TIERUP_THRESHOLD" "1"}))
  (when jolt-b
    (run-checked! (str "Verify: Jolt B (" jolt-b ") JOLT_TIERUP_THRESHOLD=1")
                  [jolt-b "-M" "-m" "core-match-exp.verify"]
                  {"JOLT_TIERUP_THRESHOLD" "1"})))

(defn read-sample [out]
  (let [line (.readLine out)
        [_ checksum nanos] (re-matches #"\[(\d+) (\d+)\]" (or line ""))]
    (when-not checksum
      (throw (ex-info (str "Invalid measurement line: " (pr-str line)) {})))
    [(parse-long checksum) (parse-long nanos)]))

(defn measure-runtime [{:keys [name cmd]} {:keys [warmup samples scale]}]
  (let [argv  (into cmd ["--scale" (str scale)])
        start (System/nanoTime)
        child (process/process {:cmd argv :dir exp-dir :in :pipe :err :inherit
                                :shutdown process/destroy-tree})]
    (try
      (with-open [out (io/reader (:out child))]
        (let [ready   (.readLine out)
              load-ms (/ (- (System/nanoTime) start) 1e6)]
          (when-not (= "workload-ready" ready)
            (throw (ex-info (str name ": missing workload-ready, got " (pr-str ready)) {})))
          (let [rows
                (with-open [in (io/writer (:in child))]
                  (mapv (fn [{:keys [id iters]}]
                          (.write in (str "prepare " id "\n"))
                          (.flush in)
                          (when-not (= "prepared" (.readLine out))
                            (throw (ex-info (str name ": failed prepare " id) {})))
                          (let [total-iters (* scale iters)
                                res (reduce (fn [acc i]
                                              (.write in "run\n")
                                              (.flush in)
                                              (let [[cs nanos] (read-sample out)
                                                    us-per-iter (/ (double nanos) (* 1000.0 total-iters))]
                                                (when (and (:checksum acc) (not= cs (:checksum acc)))
                                                  (throw (ex-info (str name " checksum drift on " id)
                                                                  {:expected (:checksum acc) :got cs})))
                                                (cond-> (assoc acc :checksum cs)
                                                  (>= i warmup) (update :us conj us-per-iter))))
                                            {:checksum nil :us []}
                                            (range (+ warmup samples)))]
                            {:id id :checksum (:checksum res) :us (:us res)}))
                        profile-specs))]
            (when-not (zero? (:exit @child))
              (throw (ex-info (str name " exited " (:exit @child)) {})))
            {:name name :load-ms load-ms :rows rows})))
      (finally
        (when (.isAlive (:proc child)) (process/destroy-tree child))))))

(defn build-runtimes [{:keys [jolt jolt-b jvm? jolt-lib?]}]
  (cond-> [{:id :jolt-stock :name "Jolt (stock)"
            :cmd [jolt "-M" "-m" "core-match-exp.measure" "--engine" "stock"]}]
    jolt-b    (conj {:id :jolt-b-stock :name "Jolt B (stock)"
                     :cmd [jolt-b "-M" "-m" "core-match-exp.measure" "--engine" "stock"]})
    jolt-lib? (conj {:id :jolt-lib :name "Jolt (core.match-jolt)"
                     :cmd [jolt "-M:jolt-lib" "-m" "core-match-exp.measure" "--engine" "jolt-lib"]})
    jvm?      (conj {:id :jvm-stock :name "JVM Clojure (stock)"
                     :cmd ["clojure" "-Srepro" "-M" "-m" "core-match-exp.measure" "--engine" "stock"]})))

(defn run-bench! [opts]
  (let [rts (build-runtimes opts)]
    (println (format "Running core.match benchmark (jolt=%s, warmup=%d, samples=%d, launches=%d, scale=%d)"
                     (:jolt opts) (:warmup opts) (:samples opts) (:launches opts) (:scale opts)))
    (when (:csv opts)
      (when-not (fs/exists? (:csv opts))
        (spit (:csv opts) "launch,runtime,profile,checksum,load_ms,median_us\n")))
    (let [all-runs
          (vec
            (for [launch (range 1 (inc (:launches opts)))
                  rt rts]
              (let [r (measure-runtime rt opts)]
                (when (:csv opts)
                  (doseq [{:keys [id checksum us]} (:rows r)]
                    (spit (:csv opts)
                          (format "%d,%s,%s,%d,%.3f,%.3f\n"
                                  launch (:name rt) id checksum (:load-ms r) (median us))
                          :append true)))
                (assoc r :rt-id (:id rt) :launch launch))))]

      ;; Cross-runtime checksum verification
      (doseq [{:keys [id]} profile-specs]
        (let [checksums (set (for [run all-runs
                                   row (:rows run)
                                   :when (= id (:id row))]
                               (:checksum row)))]
          (when-not (= 1 (count checksums))
            (throw (ex-info (str "Cross-runtime checksum mismatch on " id) {:checksums checksums})))))

      ;; Print load times
      (println "\nStartup / load (median ms):")
      (doseq [{:keys [id name]} rts]
        (let [loads (map :load-ms (filter #(= id (:rt-id %)) all-runs))]
          (printf "  %-24s %8.1f ms\n" name (median loads))))

      ;; Print side-by-side table
      (println "\nExecution (median us/iter across all launches/samples, lower is better):")
      (printf "  %-36s" "Workload")
      (doseq [{:keys [name]} rts] (printf " %16s" name))
      (println)
      (doseq [{:keys [id label]} profile-specs]
        (printf "  %-36s" label)
        (doseq [{rt-id :id} rts]
          (let [samples (mapcat :us
                                (for [run all-runs :when (= rt-id (:rt-id run))
                                      row (:rows run) :when (= id (:id row))]
                                  row))]
            (printf " %13.2f us" (median samples))))
        (println))
      (println "\nAll cross-runtime checksums matched!"))))

(let [opts (parse-opts *command-line-args*)]
  (if (:verify opts)
    (run-verify! opts)
    (run-bench! opts)))
