(ns opt-spike.bench
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def script-dir (fs/parent (fs/absolutize *file*)))
(def repo-root (fs/parent (fs/parent script-dir)))
(def spike-dir (str script-dir))
(def out-dir (str (fs/path repo-root "target" "opt-spike")))

(def all-labels
  ["sum-squares 500k"
   "fib 32"
   "tak 24 16 8"
   "protocol dispatch 500k"
   "record field 500k"
   "double-array gamma 64k"
   "float-array rgb-pow 32k"])

(def c-labels
  ["double-array gamma 64k"
   "float-array rgb-pow 32k"])

(def expected-labels-by-mode
  {"blood-interp" all-labels
   "blood-run"    all-labels
   "blood-comp"   all-labels
   "chez-run"     all-labels
   "chez-build"   all-labels
   "chez-opt-cw"  all-labels
   "c-O2"         c-labels})

(def usage
  "Usage: bb benchmarks/opt-spike/bench.bb [OPTIONS]
  --blood BIN    Blood Jolt executable (default $BLOOD_JOLT or target/blood-jolt/jolt)
  --chez BIN     Chez Jolt executable (default $CHEZ_JOLT or jolt)
  --edn FILE     Optional path to write structured EDN results
  --help         Show this help")

(defn resolve-binary [path-or-name label]
  (or (some-> (fs/which path-or-name) fs/absolutize str)
      (when (fs/exists? path-or-name) (str (fs/absolutize path-or-name)))
      (throw (ex-info (str label " executable not found: " path-or-name)
                      {:label label :path path-or-name}))))

(defn parse-args [args]
  (let [def-blood (or (System/getenv "BLOOD_JOLT")
                      (str (fs/path repo-root "target" "blood-jolt" "jolt")))
        def-chez (or (System/getenv "CHEZ_JOLT") "jolt")]
    (loop [[a & more] args
           opts {:blood def-blood :chez def-chez :edn nil}]
      (case a
        nil opts
        "--help" {:help true}
        "--blood" (do
                    (when (or (nil? (first more)) (str/blank? (first more)))
                      (throw (ex-info "Missing value for --blood" {})))
                    (recur (rest more) (assoc opts :blood (first more))))
        "--chez" (do
                   (when (or (nil? (first more)) (str/blank? (first more)))
                     (throw (ex-info "Missing value for --chez" {})))
                   (recur (rest more) (assoc opts :chez (first more))))
        "--edn" (do
                  (when (or (nil? (first more)) (str/blank? (first more)))
                    (throw (ex-info "Missing value for --edn" {})))
                  (recur (rest more) (assoc opts :edn (str (fs/absolutize (first more))))))
        (throw (ex-info (str "Unknown argument: " a "\n" usage) {:arg a}))))))

(defn run-cmd! [cmd & {:keys [env dir label]}]
  (let [res (apply p/shell {:out :string :err :string :continue true
                            :dir (or dir spike-dir)
                            :extra-env env}
                   cmd)]
    (when (not= 0 (:exit res))
      (binding [*out* *err*]
        (println "COMMAND FAILED:" (or label (first cmd)) (pr-str cmd) "exit=" (:exit res))
        (when-not (str/blank? (:out res))
          (println "STDOUT:" (str/trim (:out res))))
        (when-not (str/blank? (:err res))
          (println "STDERR:" (str/trim (:err res)))))
      (throw (ex-info (str "Subprocess failed" (when label (str " (" label ")"))
                           " with exit code " (:exit res))
                      {:label label
                       :cmd cmd
                       :exit (:exit res)
                       :stdout (:out res)
                       :stderr (:err res)})))
    res))

(defn normalize-checksum
  "Normalize checksum strings so equivalent numeric formatting (e.g. 123 vs 123.0)
  agrees across runtimes while preserving exact numeric value."
  [s]
  (let [trimmed (str/trim (str s))]
    (if (re-matches #"-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?" trimmed)
      (try
        (let [^java.math.BigDecimal bd (.stripTrailingZeros (java.math.BigDecimal. trimmed))]
          (if (<= (.scale bd) 0)
            (str (.toBigIntegerExact bd))
            (.toPlainString bd)))
        (catch Exception _ trimmed))
      trimmed)))

(defn parse-rows [mode-name out]
  (reduce
   (fn [acc line]
     (if-not (str/starts-with? line "OPTBENCH|")
       acc
       (let [parts (str/split line #"\|" -1)]
         (when (not= 5 (count parts))
           (throw (ex-info (str "Malformed OPTBENCH row in " mode-name)
                           {:mode mode-name :line line})))
         (let [[_ label med best check] parts
               med-ns (try (Double/parseDouble med) (catch Exception _ nil))
               best-ns (try (Double/parseDouble best) (catch Exception _ nil))]
           (when (or (str/blank? label)
                     (nil? med-ns) (Double/isNaN med-ns) (Double/isInfinite med-ns) (neg? med-ns)
                     (nil? best-ns) (Double/isNaN best-ns) (Double/isInfinite best-ns) (neg? best-ns)
                     (str/blank? check))
             (throw (ex-info (str "Invalid OPTBENCH fields in " mode-name)
                             {:mode mode-name :line line})))
           (when (contains? acc label)
             (throw (ex-info (str "Duplicate OPTBENCH row in " mode-name ": " label)
                             {:mode mode-name :label label})))
           (assoc acc label {:med-ms (/ med-ns 1e6)
                             :best-ms (/ best-ns 1e6)
                             :check (str/trim check)
                             :norm-check (normalize-checksum check)})))))
   {}
   (str/split-lines (or out ""))))

(defn parse-opt-stats [err]
  (when-let [line (first (filter #(str/starts-with? (str/trim %) "opt stats:")
                                 (str/split-lines (or err ""))))]
    (when-let [[_ regions fn-r loop-r skip-r code-b comp-ns dec-ns ssa-ns opt-ns ra-ns emit-ns
                entries steps ok deopt preempt ovf bnd guard div0 nan depth dep]
               (re-find
                #"opt stats: regions=(\d+) \(fn=(\d+), loop=(\d+), skip=(\d+)\) code=(\d+)B compile_ns=(\d+) \(decode=(\d+) ssa=(\d+) opt=(\d+) ra=(\d+) emit=(\d+)\) entries=(\d+) steps=(\d+) exits\(ok=(\d+) deopt=(\d+) preempt=(\d+) ovf=(\d+) bnd=(\d+) guard=(\d+) div0=(\d+) nan=(\d+) depth=(\d+) dep=(\d+)\)"
                line)]
      {:compiled-regions (parse-long regions)
       :func-regions (parse-long fn-r)
       :loop-regions (parse-long loop-r)
       :skipped-regions (parse-long skip-r)
       :code-bytes (parse-long code-b)
       :compile-ns (parse-long comp-ns)
       :decode-ns (parse-long dec-ns)
       :ssa-ns (parse-long ssa-ns)
       :opt-ns (parse-long opt-ns)
       :regalloc-ns (parse-long ra-ns)
       :emit-ns (parse-long emit-ns)
       :entries (parse-long entries)
       :native-steps (parse-long steps)
       :exits {:ok (parse-long ok)
               :deopt (parse-long deopt)
               :preempt (parse-long preempt)
               :overflow (parse-long ovf)
               :bounds (parse-long bnd)
               :type-guard (parse-long guard)
               :div-zero (parse-long div0)
               :nan-box (parse-long nan)
               :depth-limit (parse-long depth)
               :dep-invalid (parse-long dep)}})))

(defn verify-results! [results]
  (let [missing
        (vec
         (for [[mode expected] expected-labels-by-mode
               lbl expected
               :when (nil? (get-in results [mode :rows lbl]))]
           {:mode mode :label lbl}))
        mismatches
        (vec
         (for [lbl all-labels
               :let [mode-checks (into (sorted-map)
                                       (for [[mode expected] expected-labels-by-mode
                                             :when (some #{lbl} expected)
                                             :let [row (get-in results [mode :rows lbl])]
                                             :when row]
                                         [mode {:raw (:check row) :norm (:norm-check row)}]))
                     distinct-norms (set (map :norm (vals mode-checks)))]
               :when (> (count distinct-norms) 1)]
           {:label lbl :checksums mode-checks}))]
    (when (or (seq missing) (seq mismatches))
      (binding [*out* *err*]
        (when (seq missing)
          (println "MISSING BENCHMARK ROWS:")
          (doseq [{:keys [mode label]} missing]
            (println (format "  mode=%s missing=%s" mode label))))
        (when (seq mismatches)
          (println "CHECKSUM MISMATCHES:")
          (doseq [{:keys [label checksums]} mismatches]
            (println (format "  workload=%s" label))
            (doseq [[m {:keys [raw norm]}] checksums]
              (println (format "    %-13s raw=%s norm=%s" m raw norm))))))
      (throw (ex-info "opt-spike verification failed"
                      {:missing missing :mismatches mismatches})))))

(defn fmt-ms [x]
  (if x (format "%.3f" (double x)) "n/a"))

(defn save-edn! [path data]
  (let [f (fs/absolutize path)]
    (fs/create-dirs (fs/parent f))
    (let [tmp (fs/create-temp-file {:dir (fs/parent f) :prefix "opt-spike-"})]
      (try
        (spit (str tmp) (pr-str data))
        (fs/move tmp f {:replace-existing true :atomic-move true})
        (finally (fs/delete-if-exists tmp))))))

(defn run-suite! [{:keys [blood chez edn]}]
  (let [blood-bin (resolve-binary blood "Blood Jolt")
        chez-bin (resolve-binary chez "Chez Jolt")]
    (.mkdirs (io/file out-dir))
    (let [deps-file (io/file spike-dir "deps.edn")]
      (when-not (.exists deps-file)
        (spit deps-file "{:paths [\".\"]}\n")))

    ;; Build scalar C reference
    (let [c-bin (str out-dir "/ref-c")]
      (run-cmd! ["clang" "-O2" "-fno-fast-math" (str spike-dir "/ref.c") "-lm" "-o" c-bin]
                :label "clang-ref")

      ;; Build Chez binaries
      (let [chez-rel (str out-dir "/kernels-chez")
            chez-opt (str out-dir "/kernels-chez-opt-cw")
            _ (println "Building Chez release & --opt --closed-world...")
            t0 (System/nanoTime)
            _ (run-cmd! [chez-bin "build" "-m" "kernels" "-o" chez-rel]
                        :env {"JOLT_AOT_CACHE" "1"} :label "chez-build")
            chez-rel-build-ms (/ (- (System/nanoTime) t0) 1e6)
            t1 (System/nanoTime)
            _ (run-cmd! [chez-bin "build" "--opt" "--closed-world" "-m" "kernels" "-o" chez-opt]
                        :env {"JOLT_AOT_CACHE" "1"} :label "chez-build-opt-cw")
            chez-opt-build-ms (/ (- (System/nanoTime) t1) 1e6)
            modes [["blood-interp" [blood-bin "run" "-m" "kernels"] {"JOLT_NO_JIT" "1"}]
                   ["blood-run"    [blood-bin "run" "-m" "kernels"] {}]
                   ["blood-comp"   [blood-bin "compile" "--stats" "--require-native" "-m" "kernels"] {}]
                   ["chez-run"     [chez-bin "run" "-m" "kernels"] {"JOLT_AOT_CACHE" "1"}]
                   ["chez-build"   [chez-rel] {}]
                   ["chez-opt-cw"  [chez-opt] {}]
                   ["c-O2"         [c-bin] {}]]
            results (into {}
                          (for [[name cmd env] modes]
                            (let [t0 (System/nanoTime)
                                  res (run-cmd! cmd :env env :label name)
                                  wall-ms (/ (- (System/nanoTime) t0) 1e6)
                                  rows (parse-rows name (:out res))
                                  opt-stats (when (= name "blood-comp") (parse-opt-stats (:err res)))]
                              (println (format "  %-13s exit=%d wall=%.1fms" name (:exit res) wall-ms))
                              (when (and (= name "blood-comp") (not (str/blank? (:err res))))
                                (println "   " (str/trim (:err res))))
                              [name (cond-> {:rows rows
                                             :wall-ms wall-ms
                                             :err (:err res)
                                             :exit (:exit res)}
                                      opt-stats (assoc :opt-stats opt-stats))])))]
        (verify-results! results)
        (println)
        (println (format "Chez build times: release=%.0fms  --opt --closed-world=%.0fms" chez-rel-build-ms chez-opt-build-ms))
        (println)
        (println "| Workload | C -O2 | Blood interp | Blood run | Blood compile | Chez run | Chez build | Chez opt+cw | compile vs run | compile vs opt+cw | checksum |")
        (println "| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | --- |")
        (doseq [lbl all-labels]
          (let [g (fn [m] (get-in results [m :rows lbl :med-ms]))
                chk (fn [m] (get-in results [m :rows lbl :norm-check]))
                bc (g "blood-comp")
                br (g "blood-run")
                co (g "chez-opt-cw")
                c-vs-r (if (and bc br (> bc 0)) (format "%.2fx" (/ br bc)) "n/a")
                c-vs-o (if (and bc co (> bc 0)) (format "%.2fx" (/ co bc)) "n/a")
                ck (chk "blood-comp")]
            (println (format "| %s | %s | %s | %s | %s | %s | %s | %s | %s faster | %s | `%s` |"
                             lbl (fmt-ms (g "c-O2")) (fmt-ms (g "blood-interp"))
                             (fmt-ms br) (fmt-ms bc) (fmt-ms (g "chez-run"))
                             (fmt-ms (g "chez-build")) (fmt-ms co) c-vs-r c-vs-o ck))))
        (let [report {:status :ok
                      :blood-bin blood-bin
                      :chez-bin chez-bin
                      :chez-build-ms {:release chez-rel-build-ms
                                      :opt-closed-world chez-opt-build-ms}
                      :opt-stats (get-in results ["blood-comp" :opt-stats])
                      :workloads (into {}
                                       (for [lbl all-labels]
                                         [lbl {:checksum (get-in results ["blood-comp" :rows lbl :norm-check])
                                               :modes (into {}
                                                            (for [[m data] results
                                                                  :let [row (get-in data [:rows lbl])]
                                                                  :when row]
                                                              [m (select-keys row [:med-ms :best-ms :check :norm-check])]))}]))
                      :wall-ms (into {} (for [[m data] results] [m (:wall-ms data)]))}]
          (when edn
            (save-edn! edn report)
            (println)
            (println "Wrote EDN report to" edn))
          report)))))

(defn -main [& args]
  (try
    (let [opts (parse-args args)]
      (if (:help opts)
        (do (println usage) 0)
        (do (run-suite! opts) 0)))
    (catch Exception e
      (binding [*out* *err*]
        (println "ERROR:" (ex-message e)))
      1)))

(when (= (fs/absolutize *file*)
         (some-> (System/getProperty "babashka.file") fs/absolutize))
  (System/exit (apply -main *command-line-args*)))
