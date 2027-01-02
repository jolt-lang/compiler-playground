#!/usr/bin/env bb
;; Wave 1 measurement harness for Epic #11:
;;   "Blood Jolt IR-to-machine-code optimizing compiler roadmap"
;;
;; Benchmarks:
;;   - partial : small realistic multi-namespace CLI fixture (cold, warm,
;;               delayed optional feature via requiring-resolve x2, persistent
;;               steady-state batches, strict init-order & unused-sentinel checks)
;;   - 50k     : 50k-LOC generated Clojure workload (cold load, warm cache load,
;;               persistent steady-state execution, oracle checksum verification)
;;   - all     : runs both partial and 50k
;;
;; Works in baseline mode against current target/blood-jolt/jolt without
;; requiring future wave flags (--bundle, --summary, --tier2, --native-cache).
;; When future-wave flags are passed before Waves 2-11 land, unsupported flags
;; are recorded cleanly in the EDN report rather than crashing.
(ns opt-roadmap.bench
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [clojure.string :as str]))

(def script-dir (fs/parent (fs/absolutize *file*)))
(def repo-root (fs/parent (fs/parent script-dir)))
(def partial-dir (fs/path script-dir "partial"))
(def gen-kit (fs/path repo-root "code-generators" "generated-project"))
(def mac? (str/starts-with? (str/lower-case (System/getProperty "os.name")) "mac"))

(load-file (str (fs/path gen-kit "oracle.bb")))
(alias 'oracle 'generated-project.oracle)

(def expected-basic-trace ["partial.util" "partial.core" "partial.main"])
(def expected-optional-trace ["partial.util" "partial.core" "partial.main" "partial.optional"])
(def unused-sentinel-ns "partial.unused")

(def usage
  "Usage: bb benchmarks/opt-roadmap/bench.bb [OPTIONS]

  --case CASE          partial | 50k | all (default: all)
  --runs N             Fresh-process runs per latency scenario (default: 10)
  --batches N          Persistent-process steady-state batches (default: 5)
  --iters N            Iterations per 50k persistent batch (default: 10)
  --preset NAME        Generated-project preset for 50k case (default: calibrated)
  --seed N             Generated-project seed for 50k case (default: 7)
  --out FILE           Write structured EDN report to FILE
  --blood BIN          Blood Jolt binary (default: $BLOOD_JOLT or target/blood-jolt/jolt)
  --chez BIN           Chez Jolt binary (default: $CHEZ_JOLT or jolt)
  --timeout SEC        Per-process timeout in seconds (default: 180)
  --keep-dir DIR       Keep generated 50k project in DIR instead of temp dir
  --strict-flags       Fail if any requested future-wave CLI flag is unsupported
  --strict-init        Fail on duplicate requiring-resolve namespace re-init in Blood Jolt

Future-wave flags (Waves 2-11; recorded gracefully if not yet implemented):
  --bundle FILE        Bundle artifact path (Waves 2/4/5)
  --summary            Enable namespace summary/index mode (Waves 3/4)
  --no-summary         Disable namespace summary/index mode
  --tier2              Enable Tier-2 optimizing compiler (Waves 7-9)
  --no-tier2           Disable Tier-2 optimizing compiler
  --native-cache DIR   Persistent native code cache directory (Wave 10)
  --help               Show this help")

;; ---------------------------------------------------------------------------
;; Argument parsing & binary resolution
;; ---------------------------------------------------------------------------

(defn resolve-binary [path-or-name label]
  (or (some-> (fs/which path-or-name) fs/absolutize str)
      (when (fs/exists? path-or-name) (str (fs/absolutize path-or-name)))
      (throw (ex-info (str label " executable not found: " path-or-name)
                      {:label label :path path-or-name}))))

(defn require-val! [flag v]
  (when (or (nil? v) (str/blank? v) (str/starts-with? v "--"))
    (throw (ex-info (str "Missing value for " flag) {:flag flag})))
  v)

(defn parse-pos-int! [flag v]
  (let [n (try (parse-long (require-val! flag v)) (catch Exception _ nil))]
    (when-not (and n (pos? n))
      (throw (ex-info (str flag " requires a positive integer") {:flag flag :value v})))
    n))

(defn parse-args [args]
  (let [def-blood (or (System/getenv "BLOOD_JOLT")
                      (str (fs/path repo-root "target" "blood-jolt" "jolt")))
        def-chez (or (System/getenv "CHEZ_JOLT") "jolt")]
    (loop [[a & more] args
           opts {:case "all"
                 :runs 10
                 :batches 5
                 :iters 10
                 :preset "calibrated"
                 :seed 7
                 :out nil
                 :blood def-blood
                 :chez def-chez
                 :bundle nil
                 :summary nil
                 :tier2 nil
                 :native-cache nil
                 :timeout 180
                 :keep-dir nil
                 :strict-flags false
                 :strict-init false}]
      (case a
        nil
        (do
          (when-not (#{"partial" "50k" "all"} (:case opts))
            (throw (ex-info (str "Invalid --case: " (:case opts) " (expected partial|50k|all)")
                            {:case (:case opts)})))
          opts)
        "--help" {:help true}
        "--case" (recur (rest more) (assoc opts :case (require-val! "--case" (first more))))
        "--runs" (recur (rest more) (assoc opts :runs (parse-pos-int! "--runs" (first more))))
        "--batches" (recur (rest more) (assoc opts :batches (parse-pos-int! "--batches" (first more))))
        "--iters" (recur (rest more) (assoc opts :iters (parse-pos-int! "--iters" (first more))))
        "--preset" (recur (rest more) (assoc opts :preset (require-val! "--preset" (first more))))
        "--seed" (recur (rest more) (assoc opts :seed (parse-long (require-val! "--seed" (first more)))))
        "--out" (recur (rest more) (assoc opts :out (str (fs/absolutize (require-val! "--out" (first more))))))
        "--blood" (recur (rest more) (assoc opts :blood (require-val! "--blood" (first more))))
        "--chez" (recur (rest more) (assoc opts :chez (require-val! "--chez" (first more))))
        "--bundle" (recur (rest more) (assoc opts :bundle (str (fs/absolutize (require-val! "--bundle" (first more))))))
        "--summary" (recur more (assoc opts :summary true))
        "--no-summary" (recur more (assoc opts :summary false))
        "--tier2" (recur more (assoc opts :tier2 true))
        "--no-tier2" (recur more (assoc opts :tier2 false))
        "--native-cache" (recur (rest more) (assoc opts :native-cache (str (fs/absolutize (require-val! "--native-cache" (first more))))))
        "--timeout" (recur (rest more) (assoc opts :timeout (parse-pos-int! "--timeout" (first more))))
        "--keep-dir" (recur (rest more) (assoc opts :keep-dir (str (fs/absolutize (require-val! "--keep-dir" (first more))))))
        "--strict-flags" (recur more (assoc opts :strict-flags true))
        "--strict-init" (recur more (assoc opts :strict-init true))
        (throw (ex-info (str "Unknown argument: " a "\n\n" usage) {:arg a}))))))

;; ---------------------------------------------------------------------------
;; Statistics, RSS, and telemetry parsers
;; ---------------------------------------------------------------------------

(defn median [xs]
  (when (seq xs)
    (let [s (vec (sort (map double xs)))
          n (count s)]
      (if (odd? n)
        (nth s (quot n 2))
        (/ (+ (nth s (dec (quot n 2))) (nth s (quot n 2))) 2.0)))))

(defn percentile
  "Linear-interpolated percentile (R-7 definition), p in [0, 100]."
  [xs p]
  (when (seq xs)
    (let [s (vec (sort (map double xs)))
          n (count s)]
      (if (= 1 n)
        (first s)
        (let [h (* (/ (double p) 100.0) (dec n))
              lo (int (Math/floor h))
              hi (int (Math/ceil h))
              frac (- h lo)]
          (+ (nth s lo) (* frac (- (nth s hi) (nth s lo)))))))))

(defn summarize-metric [xs]
  (let [vals (mapv double xs)
        n (count vals)]
    (when (pos? n)
      {:n n
       :min (apply min vals)
       :median (median vals)
       :p95 (percentile vals 95)
       :max (apply max vals)
       :mean (/ (reduce + 0.0 vals) (double n))
       :samples vals})))

(defn parse-rss [err]
  (if mac?
    (when-let [[_ b] (re-find #"(\d+)\s+maximum resident set size" (or err ""))]
      (let [bytes (parse-long b)]
        {:rss-bytes bytes :rss-mb (/ (double bytes) 1048576.0)}))
    (when-let [[_ kb] (re-find #"Maximum resident set size \(kbytes\):\s+(\d+)" (or err ""))]
      (let [kbytes (parse-long kb)]
        {:rss-bytes (* kbytes 1024) :rss-mb (/ (double kbytes) 1024.0)}))))

(defn parse-profile-boot
  "Parse JOLT_PROFILE_BOOT=1 lines emitted by Blood Jolt on stderr."
  [err]
  (let [lines (str/split-lines (or err ""))
        boot-line (first (filter #(str/starts-with? (str/trim %) "boot_ms=") lines))
        gc-line (first (filter #(str/starts-with? (str/trim %) "gc_prof(us):") lines))
        fork-line (first (filter #(str/starts-with? (str/trim %) "supervisor_fork_ns=") lines))]
    (when (or boot-line gc-line fork-line)
      (let [parse-kv (fn [s]
                       (into {}
                             (for [[_ k v] (re-seq #"([a-zA-Z0-9_]+)=([^\s]+)" s)]
                               [(keyword (str/replace k "_" "-"))
                                (if (re-matches #"-?\d+" v) (parse-long v) v)])))
            base (if boot-line (parse-kv boot-line) {})
            fork (when fork-line (parse-kv fork-line))
            gc (when gc-line (parse-kv (subs (str/trim gc-line) (count "gc_prof(us):"))))
            merged (cond-> (merge base fork)
                     gc (assoc :gc-prof-us gc))]
        merged))))

(defn parse-opt-stats
  "Parse OptStats line emitted by Blood Jolt `compile --stats` on stderr."
  [err]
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

(defn dir-size-bytes [dir]
  (if (and dir (fs/exists? dir))
    (reduce (fn [acc p]
              (if (fs/regular-file? p) (+ acc (fs/size p)) acc))
            0
            (fs/glob dir "**"))
    0))

(defn delete-tree-safe! [p]
  (when (and p (fs/exists? p))
    (loop [tries 8]
      (let [ok? (try (fs/delete-tree p) true (catch Exception _ false))]
        (when (and (not ok?) (pos? tries) (fs/exists? p))
          (Thread/sleep 50)
          (recur (dec tries)))))))

(defn copy-dir-contents! [src dst]
  (fs/create-dirs dst)
  (when (fs/exists? src)
    (doseq [p (fs/list-dir src)]
      (let [target (fs/path dst (fs/file-name p))]
        (if (fs/directory? p)
          (fs/copy-tree p target)
          (fs/copy p target {:replace-existing true}))))))

;; ---------------------------------------------------------------------------
;; Subprocess helpers (with /usr/bin/time RSS + strict error handling)
;; ---------------------------------------------------------------------------

(defn time-wrap-cmd [cmd]
  (into (if mac? ["/usr/bin/time" "-l"] ["/usr/bin/time" "-v"]) cmd))

(defn run-cmd!
  "Execute a command with timeout and optional /usr/bin/time RSS capture.
  Throws ex-info on timeout or nonzero exit."
  [{:keys [cmd dir env timeout-sec measure-rss? label]
    :or {timeout-sec 180 measure-rss? true}}]
  (let [full-cmd (if measure-rss? (time-wrap-cmd cmd) (vec cmd))
        t0 (System/nanoTime)
        proc (process/process {:cmd full-cmd
                               :dir (str dir)
                               :extra-env env
                               :out :string
                               :err :string
                               :shutdown process/destroy-tree})
        res (deref proc (* 1000 timeout-sec) ::timeout)
        wall-ms (/ (- (System/nanoTime) t0) 1e6)]
    (when (= ::timeout res)
      (process/destroy-tree proc)
      (throw (ex-info (str "Command timed out after " timeout-sec "s"
                           (when label (str " (" label ")")))
                      {:label label :cmd cmd :timeout-sec timeout-sec})))
    (when (not= 0 (:exit res))
      (throw (ex-info (str "Command failed with exit " (:exit res)
                           (when label (str " (" label ")")))
                      {:label label
                       :cmd cmd
                       :exit (:exit res)
                       :stdout (subs (or (:out res) "") 0 (min 1200 (count (or (:out res) ""))))
                       :stderr (subs (or (:err res) "") 0 (min 1200 (count (or (:err res) ""))))})))
    (let [rss (when measure-rss? (parse-rss (:err res)))
          boot-profile (parse-profile-boot (:err res))
          opt-stats (parse-opt-stats (:err res))]
      (cond-> {:exit (:exit res)
               :cmd (vec cmd)
               :wall-ms wall-ms
               :stdout (:out res)
               :stderr (:err res)}
        rss (merge rss)
        boot-profile (assoc :boot-profile boot-profile)
        opt-stats (assoc :opt-stats opt-stats)))))

(defn capture-quiet [cmd]
  (try
    (let [res (process/shell {:out :string :err :string :continue true} (str/join " " cmd))]
      (when (zero? (:exit res))
        (str/trim (:out res))))
    (catch Exception _ nil)))

(defn capture-cmd [cmd]
  (try
    (let [res (apply process/shell {:out :string :err :string :continue true} cmd)]
      {:exit (:exit res) :out (str/trim (:out res)) :err (str/trim (:err res))})
    (catch Exception e
      {:exit -1 :out "" :err (ex-message e)})))

;; ---------------------------------------------------------------------------
;; Toolchain & future-wave CLI capability probing
;; ---------------------------------------------------------------------------

(defn probe-blood-capabilities [blood-bin]
  (let [help (capture-cmd [blood-bin "--help"])
        text (str (:out help) "\n" (:err help))]
    {:help-exit (:exit help)
     :compile (boolean (re-find #"(?m)^\s+compile\b" text))
     :bundle (boolean (re-find #"(?:--bundle|\bbundle\b)" text))
     :summary (boolean (re-find #"--(?:no-)?summary\b" text))
     :tier2 (boolean (re-find #"--(?:no-)?tier2\b" text))
     :native-cache (boolean (re-find #"--native-cache\b" text))}))

(defn resolve-wave-flags [opts caps]
  (let [entries
        (cond-> {}
          (some? (:bundle opts))
          (assoc :bundle
                 (let [sup (:bundle caps)]
                   (cond-> {:requested (:bundle opts)
                            :supported? sup
                            :applied? sup
                            :status (if sup :applied :unsupported-not-yet-implemented)
                            :note (if sup
                                    "Passed to Blood Jolt"
                                    "Not advertised in blood-jolt --help (pending Waves 2/4/5)")}
                     (and (:bundle opts) (fs/exists? (:bundle opts)))
                     (assoc :artifact-bytes (fs/size (:bundle opts))))))

          (some? (:summary opts))
          (assoc :summary
                 (let [sup (:summary caps)
                       flag (if (:summary opts) "--summary" "--no-summary")]
                   {:requested flag
                    :supported? sup
                    :applied? sup
                    :status (if sup :applied :unsupported-not-yet-implemented)
                    :note (if sup
                            "Passed to Blood Jolt"
                            "Not advertised in blood-jolt --help (pending Waves 3/4)")}))

          (some? (:tier2 opts))
          (assoc :tier2
                 (let [sup (:tier2 caps)
                       flag (if (:tier2 opts) "--tier2" "--no-tier2")]
                   {:requested flag
                    :supported? sup
                    :applied? sup
                    :status (if sup :applied :unsupported-not-yet-implemented)
                    :note (if sup
                            "Passed to Blood Jolt"
                            "Not advertised in blood-jolt --help (pending Waves 7-9)")}))

          (some? (:native-cache opts))
          (assoc :native-cache
                 (let [sup (:native-cache caps)]
                   {:requested (:native-cache opts)
                    :supported? sup
                    :applied? sup
                    :status (if sup :applied :unsupported-not-yet-implemented)
                    :note (if sup
                            "Passed to Blood Jolt"
                            "Not advertised in blood-jolt --help (pending Wave 10)")})))
        extra-args
        (cond-> []
          (get-in entries [:bundle :applied?]) (into ["--bundle" (:bundle opts)])
          (get-in entries [:summary :applied?]) (conj (get-in entries [:summary :requested]))
          (get-in entries [:tier2 :applied?]) (conj (get-in entries [:tier2 :requested]))
          (get-in entries [:native-cache :applied?]) (into ["--native-cache" (:native-cache opts)]))
        unsupported (vec (for [[k v] entries :when (not (:supported? v))] [k (:requested v)]))]
    (when (and (:strict-flags opts) (seq unsupported))
      (throw (ex-info "Requested future-wave CLI flags are not supported by this Blood Jolt binary"
                      {:unsupported unsupported :capabilities caps})))
    (when (seq unsupported)
      (binding [*out* *err*]
        (println "Note: running in baseline mode; future-wave flags recorded as unsupported:")
        (doseq [[k req] unsupported]
          (println (format "  %s (%s): %s" (name k) req (get-in entries [k :note]))))))
    {:flags entries
     :extra-blood-args extra-args
     :baseline-mode? (or (empty? entries) (empty? extra-args))}))

(defn host-metadata []
  {:os (System/getProperty "os.name")
   :os-version (System/getProperty "os.version")
   :arch (System/getProperty "os.arch")
   :uname (:out (capture-cmd ["uname" "-a"]))
   :cpus (.availableProcessors (Runtime/getRuntime))
   :cpu-brand (if mac?
                (:out (capture-cmd ["sysctl" "-n" "machdep.cpu.brand_string"]))
                (when (fs/exists? "/proc/cpuinfo")
                  (some->> (slurp "/proc/cpuinfo")
                           (re-find #"model name\s*:\s*(.+)")
                           second
                           str/trim)))
   :mem-bytes (when mac?
                (some-> (:out (capture-cmd ["sysctl" "-n" "hw.memsize"])) parse-long))})

(defn toolchain-metadata [blood-bin chez-bin]
  {:blood-bin blood-bin
   :blood-version (:out (capture-cmd [blood-bin "--version"]))
   :chez-bin chez-bin
   :chez-version (:out (capture-cmd [chez-bin "--version"]))
   :blood-compiler (:out (capture-cmd ["blood" "--version"]))
   :bb-version (:out (capture-cmd ["bb" "--version"]))
   :git-head (:out (capture-cmd ["git" "-C" (str repo-root) "rev-parse" "HEAD"]))})

;; ---------------------------------------------------------------------------
;; Partial CLI fixture parsing & validation
;; ---------------------------------------------------------------------------

(defn parse-partial-stdout [out]
  (let [lines (str/split-lines (or out ""))
        inits (vec (for [l lines :when (str/starts-with? l "INIT|")]
                     (subs l 5)))
        trace-line (last (filter #(str/starts-with? % "TRACE|") lines))
        trace (when trace-line
                (vec (remove str/blank? (str/split (subs trace-line 6) #","))))
        result-line (first (filter #(str/starts-with? % "RESULT|basic|") lines))
        opt1-line (first (filter #(str/starts-with? % "OPTIONAL|first|") lines))
        opt2-line (first (filter #(str/starts-with? % "OPTIONAL|second|") lines))
        parse-rec (fn [l]
                    (when l
                      (let [[_ _ dt chk] (str/split l #"\|" -1)]
                        {:ms (/ (double (parse-long dt)) 1e6)
                         :checksum (str/trim chk)})))]
    {:inits inits
     :trace trace
     :basic (parse-rec result-line)
     :optional-first (parse-rec opt1-line)
     :optional-second (parse-rec opt2-line)}))

(defn validate-partial-trace!
  "Strictly validate namespace init order and unused sentinel isolation.
  Returns {:exact-single-init? bool :duplicate-inits [...] :findings [...]}."
  [runtime-key mode parsed strict-init?]
  (let [{:keys [inits trace]} parsed
        label (str (name runtime-key) "/" (name mode))]
    (when (nil? trace)
      (throw (ex-info (str "Missing TRACE line in " label) {:parsed parsed})))
    (when (not= inits trace)
      (throw (ex-info (str "INIT marker stream disagreed with TRACE in " label)
                      {:inits inits :trace trace})))
    (when (some #{unused-sentinel-ns} inits)
      (throw (ex-info (str "FORBIDDEN sentinel namespace " unused-sentinel-ns " was initialized in " label)
                      {:inits inits})))
    (case mode
      :basic
      (do
        (when (not= expected-basic-trace inits)
          (throw (ex-info (str "Unexpected init trace in " label)
                          {:expected expected-basic-trace :actual inits})))
        {:exact-single-init? true :duplicate-inits [] :findings []})

      (:optional :persistent)
      (let [prefix (vec (take (count expected-basic-trace) inits))
            expected-set (set expected-optional-trace)
            actual-set (set inits)
            freqs (frequencies inits)
            dups (vec (sort (for [[ns c] freqs :when (> c 1)] [ns c])))
            exact? (= expected-optional-trace inits)]
        (when (not= expected-basic-trace prefix)
          (throw (ex-info (str "Startup init prefix mismatch in " label)
                          {:expected-prefix expected-basic-trace :actual inits})))
        (when (not= expected-set actual-set)
          (throw (ex-info (str "Unexpected namespace set initialized in " label)
                          {:expected expected-set :actual actual-set :trace inits})))
        (when (and (not exact?) (or (= runtime-key :chez) strict-init?))
          (throw (ex-info (str "Non-exact init trace in " label " (duplicate requiring-resolve init)")
                          {:expected expected-optional-trace :actual inits :duplicates dups})))
        {:exact-single-init? exact?
         :duplicate-inits dups
         :findings (if exact?
                     []
                     [{:code :requiring-resolve-reinitializes-loaded-ns
                       :runtime runtime-key
                       :mode mode
                       :expected expected-optional-trace
                       :actual inits
                       :duplicates dups
                       :note "Baseline Blood Jolt runtime requiring-resolve constructs a fresh Loader with empty loaded state, re-initializing loaded namespaces on each call."}])}))))

(defn run-partial-persistent-session!
  [runtime-key binary extra-args cache-dir batches timeout-sec strict-init?]
  (let [cmd (time-wrap-cmd (into [binary] (concat extra-args ["run" "-m" "partial.main" "persistent" "42"])))
        builder (ProcessBuilder. ^java.util.List cmd)
        _ (.directory builder (fs/file partial-dir))
        env (.environment builder)
        _ (.put env "JOLT_CACHE_DIR" (str cache-dir))
        _ (.put env "JOLT_AOT_CACHE" "1")
        t0 (System/nanoTime)
        proc (.start builder)
        err-fut (future (slurp (.getErrorStream proc)))
        stop! (fn []
                (when (.isAlive proc)
                  (process/destroy-tree {:proc proc})
                  (.destroyForcibly proc)))
        work-fut
        (future
          (try
            (with-open [out (io/reader (.getInputStream proc))
                        in (io/writer (.getOutputStream proc))]
              (let [inits (atom [])
                    read-until-prefix
                    (fn [prefixes]
                      (loop []
                        (let [line (.readLine out)]
                          (when (nil? line)
                            (throw (ex-info "Unexpected EOF from partial.main persistent"
                                            {:waiting-for prefixes :inits @inits})))
                          (cond
                            (str/starts-with? line "INIT|")
                            (do (swap! inits conj (subs line 5)) (recur))

                            (some #(str/starts-with? line %) prefixes)
                            line

                            :else
                            (throw (ex-info (str "Unexpected output line: " line)
                                            {:line line :waiting-for prefixes}))))))
                    _ (read-until-prefix ["READY|partial"])
                    ready-ms (/ (- (System/nanoTime) t0) 1e6)
                    send-cmd! (fn [s]
                                (.write in (str s "\n"))
                                (.flush in))
                    parse-res (fn [line expected-kind]
                                (let [[tag kind dt chk] (str/split line #"\|" -1)]
                                  (when-not (and (= "RES" tag) (= expected-kind kind))
                                    (throw (ex-info (str "Unexpected persistent response: " line)
                                                    {:expected expected-kind :line line})))
                                  {:ms (/ (double (parse-long dt)) 1e6)
                                   :checksum chk}))
                    ;; Warmup + GC
                    _ (send-cmd! "basic 42 50")
                    _ (parse-res (read-until-prefix ["RES|basic|"]) "basic")
                    _ (send-cmd! "gc")
                    _ (parse-res (read-until-prefix ["RES|gc|"]) "gc")
                    ;; Steady-state batches (default 5)
                    batch-results
                    (vec
                     (for [_ (range batches)]
                       (do
                         (send-cmd! "basic 42 200")
                         (parse-res (read-until-prefix ["RES|basic|"]) "basic"))))
                    ;; Delayed optional feature invoked TWICE in same persistent process
                    _ (send-cmd! "optional-pair 42")
                    opt1 (parse-res (read-until-prefix ["RES|optional-first|"]) "optional-first")
                    opt2 (parse-res (read-until-prefix ["RES|optional-second|"]) "optional-second")
                    ;; Trace & clean shutdown
                    _ (send-cmd! "trace")
                    trace-line (read-until-prefix ["TRACE|"])
                    trace (vec (remove str/blank? (str/split (subs trace-line 6) #",")))
                    _ (send-cmd! "quit")]
                (.close in)
                (let [exit (.waitFor proc)
                      err @err-fut]
                  (when-not (zero? exit)
                    (throw (ex-info (str "partial.main persistent exited with " exit)
                                    {:exit exit :stderr err})))
                  (let [rss (parse-rss err)
                        trace-check (validate-partial-trace!
                                     runtime-key :persistent
                                     {:inits @inits :trace trace}
                                     strict-init?)
                        batch-chks (distinct (map :checksum batch-results))]
                    (when (> (count batch-chks) 1)
                      (throw (ex-info "Inconsistent persistent batch checksums"
                                      {:runtime runtime-key :checksums batch-chks})))
                    (when (not= (:checksum opt1) (:checksum opt2))
                      (throw (ex-info "Persistent optional first/second checksum mismatch"
                                      {:runtime runtime-key :first opt1 :second opt2})))
                    (merge {:ready-ms ready-ms
                            :batch-iters 200
                            :batches batch-results
                            :batch-ms (summarize-metric (map :ms batch-results))
                            :batch-iter-ms (summarize-metric (map #(/ (:ms %) 200.0) batch-results))
                            :batch-checksum (first batch-chks)
                            :optional-first opt1
                            :optional-second opt2
                            :init-trace trace
                            :trace-check trace-check
                            :stderr err}
                           rss)))))
            (catch Exception e
              (stop!)
              (let [err (try (deref err-fut 2000 "") (catch Exception _ ""))]
                (throw (ex-info (str "Persistent partial session failed (" (name runtime-key) "): "
                                     (ex-message e))
                                (assoc (or (ex-data e) {}) :stderr err)
                                e))))))
        res (deref work-fut (* 1000 timeout-sec) ::timeout)]
    (when (= ::timeout res)
      (stop!)
      (.waitFor proc)
      (throw (ex-info (str "Persistent partial session timed out after " timeout-sec "s")
                      {:runtime runtime-key})))
    res))

(defn run-partial-runtime!
  [runtime-key binary extra-args {:keys [runs batches timeout strict-init]} caps]
  (let [base-env {"JOLT_AOT_CACHE" "1"}
        run-once! (fn [mode cache-dir extra-env]
                    (let [cmd (into [binary] (concat extra-args ["run" "-m" "partial.main" (name mode) "42"]))
                          res (run-cmd! {:cmd cmd
                                         :dir partial-dir
                                         :env (merge base-env {"JOLT_CACHE_DIR" (str cache-dir)} extra-env)
                                         :timeout-sec timeout
                                         :measure-rss? true
                                         :label (str (name runtime-key) "/partial/" (name mode))})
                          parsed (parse-partial-stdout (:stdout res))
                          trace-check (validate-partial-trace! runtime-key mode parsed strict-init)]
                      (when-not (:basic parsed)
                        (throw (ex-info (str "Missing RESULT|basic in " (name runtime-key) "/" (name mode))
                                        {:stdout (:stdout res)})))
                      (when (= mode :optional)
                        (when-not (and (:optional-first parsed) (:optional-second parsed))
                          (throw (ex-info (str "Missing OPTIONAL rows in " (name runtime-key) "/optional")
                                          {:stdout (:stdout res)})))
                        (when (not= (get-in parsed [:optional-first :checksum])
                                    (get-in parsed [:optional-second :checksum]))
                          (throw (ex-info (str "OPTIONAL first vs second checksum mismatch in " (name runtime-key))
                                          {:first (:optional-first parsed)
                                           :second (:optional-second parsed)}))))
                      {:exit (:exit res)
                       :wall-ms (:wall-ms res)
                       :rss-mb (:rss-mb res)
                       :rss-bytes (:rss-bytes res)
                       :basic-ms (get-in parsed [:basic :ms])
                       :basic-checksum (get-in parsed [:basic :checksum])
                       :optional-first-ms (get-in parsed [:optional-first :ms])
                       :optional-first-checksum (get-in parsed [:optional-first :checksum])
                       :optional-second-ms (get-in parsed [:optional-second :ms])
                       :optional-second-checksum (get-in parsed [:optional-second :checksum])
                       :init-trace (:trace parsed)
                       :trace-check trace-check
                       :boot-profile (:boot-profile res)
                       :opt-stats (:opt-stats res)
                       :stdout (:stdout res)
                       :stderr (:stderr res)}))]
    (fs/with-temp-dir [tmp {:prefix (str "opt-roadmap-partial-" (name runtime-key) "-")}]
      ;; 1. Cold fresh-process CLI runs (empty cache per run)
      (let [cold-runs
            (vec
             (for [i (range runs)]
               (let [cdir (fs/path tmp (str "cold-" i))]
                 (fs/create-dirs cdir)
                 (try
                   (let [r (run-once! :basic cdir nil)]
                     (assoc r :cache-bytes (dir-size-bytes cdir)))
                   (finally (delete-tree-safe! cdir))))))
            ;; 2. Populate shared basic warm cache once, then measure warm basic runs
            basic-cache (fs/path tmp "warm-basic-cache")
            _ (fs/create-dirs basic-cache)
            _ (run-once! :basic basic-cache nil)
            basic-cache-bytes (dir-size-bytes basic-cache)
            warm-runs
            (vec
             (for [_ (range runs)]
               (run-once! :basic basic-cache nil)))
            ;; 3. Optional delayed-feature runs (start each run from a copy of basic-cache
            ;;    so first-use loads partial.optional cold while basic startup is warm,
            ;;    then second-use runs inside the same process!)
            opt-cold-feature-runs
            (vec
             (for [i (range runs)]
               (let [cdir (fs/path tmp (str "opt-cold-" i))]
                 (copy-dir-contents! basic-cache cdir)
                 (try
                   (run-once! :optional cdir nil)
                   (finally (delete-tree-safe! cdir))))))
            ;; 4. Warm-cache optional runs (partial.optional also in disk cache)
            opt-warm-cache (fs/path tmp "warm-opt-cache")
            _ (copy-dir-contents! basic-cache opt-warm-cache)
            _ (run-once! :optional opt-warm-cache nil)
            opt-warm-cache-bytes (dir-size-bytes opt-warm-cache)
            opt-warm-runs
            (vec
             (for [_ (range runs)]
               (run-once! :optional opt-warm-cache nil)))
            ;; 5. Persistent-process session (steady-state basic batches + optional-pair)
            persist-cache (fs/path tmp "persist-cache")
            _ (copy-dir-contents! basic-cache persist-cache)
            persistent (run-partial-persistent-session!
                        runtime-key binary extra-args persist-cache batches timeout strict-init)
            ;; 6. Untimed diagnostic probes (Blood Jolt JOLT_PROFILE_BOOT=1 & compile --stats)
            probes
            (when (= runtime-key :blood)
              (let [p-cold-dir (fs/path tmp "probe-cold")
                    _ (fs/create-dirs p-cold-dir)
                    p-cold-basic (run-once! :basic p-cold-dir {"JOLT_PROFILE_BOOT" "1"})
                    p-warm-basic (run-once! :basic basic-cache {"JOLT_PROFILE_BOOT" "1"})
                    p-warm-opt (run-once! :optional opt-warm-cache {"JOLT_PROFILE_BOOT" "1"})
                    p-compile
                    (when (:compile caps)
                      (let [res (run-cmd! {:cmd [binary "compile" "--stats" "-m" "partial.main" "basic" "42"]
                                           :dir partial-dir
                                           :env {"JOLT_CACHE_DIR" (str basic-cache) "JOLT_AOT_CACHE" "1"}
                                           :timeout-sec timeout
                                           :measure-rss? true
                                           :label "blood/partial/compile-stats"})
                            parsed (parse-partial-stdout (:stdout res))]
                        (validate-partial-trace! :blood :basic parsed strict-init)
                        {:wall-ms (:wall-ms res)
                         :rss-mb (:rss-mb res)
                         :basic-checksum (get-in parsed [:basic :checksum])
                         :opt-stats (:opt-stats res)
                         :stderr (:stderr res)}))]
                {:cold-basic-boot (:boot-profile p-cold-basic)
                 :warm-basic-boot (:boot-profile p-warm-basic)
                 :warm-optional-boot (:boot-profile p-warm-opt)
                 :compile-stats p-compile}))
            ;; Verify internal consistency across runs
            all-basic-chks (distinct (concat (map :basic-checksum cold-runs)
                                             (map :basic-checksum warm-runs)
                                             (map :basic-checksum opt-cold-feature-runs)
                                             (map :basic-checksum opt-warm-runs)))
            all-opt-chks (distinct (concat (map :optional-first-checksum opt-cold-feature-runs)
                                           (map :optional-second-checksum opt-cold-feature-runs)
                                           (map :optional-first-checksum opt-warm-runs)
                                           (map :optional-second-checksum opt-warm-runs)
                                           [(get-in persistent [:optional-first :checksum])
                                            (get-in persistent [:optional-second :checksum])]))
            opt-traces (distinct (concat (map :init-trace opt-cold-feature-runs)
                                         (map :init-trace opt-warm-runs)
                                         [(:init-trace persistent)]))
            findings (vec (distinct (concat (mapcat #(get-in % [:trace-check :findings]) opt-cold-feature-runs)
                                            (mapcat #(get-in % [:trace-check :findings]) opt-warm-runs)
                                            (get-in persistent [:trace-check :findings]))))]
        (when (> (count all-basic-chks) 1)
          (throw (ex-info (str "Inconsistent basic checksums in " (name runtime-key))
                          {:checksums all-basic-chks})))
        (when (> (count all-opt-chks) 1)
          (throw (ex-info (str "Inconsistent optional checksums in " (name runtime-key))
                          {:checksums all-opt-chks})))
        (when (> (count opt-traces) 1)
          (throw (ex-info (str "Non-deterministic optional init trace in " (name runtime-key))
                          {:traces opt-traces})))
        {:runtime runtime-key
         :checksums {:basic (first all-basic-chks)
                     :optional (first all-opt-chks)
                     :batch (:batch-checksum persistent)}
         :artifacts {:basic-cache-bytes basic-cache-bytes
                     :optional-cache-bytes opt-warm-cache-bytes}
         :init-traces {:basic expected-basic-trace
                       :optional (first opt-traces)
                       :exact-single-init? (= expected-optional-trace (first opt-traces))}
         :findings findings
         :metrics
         {:cold-basic {:wall-ms (summarize-metric (map :wall-ms cold-runs))
                       :work-ms (summarize-metric (map :basic-ms cold-runs))
                       :rss-mb (summarize-metric (map :rss-mb cold-runs))}
          :warm-basic {:wall-ms (summarize-metric (map :wall-ms warm-runs))
                       :work-ms (summarize-metric (map :basic-ms warm-runs))
                       :rss-mb (summarize-metric (map :rss-mb warm-runs))}
          :optional-cold-feature {:wall-ms (summarize-metric (map :wall-ms opt-cold-feature-runs))
                                  :first-use-ms (summarize-metric (map :optional-first-ms opt-cold-feature-runs))
                                  :second-use-ms (summarize-metric (map :optional-second-ms opt-cold-feature-runs))
                                  :rss-mb (summarize-metric (map :rss-mb opt-cold-feature-runs))}
          :optional-warm-cache {:wall-ms (summarize-metric (map :wall-ms opt-warm-runs))
                                :first-use-ms (summarize-metric (map :optional-first-ms opt-warm-runs))
                                :second-use-ms (summarize-metric (map :optional-second-ms opt-warm-runs))
                                :rss-mb (summarize-metric (map :rss-mb opt-warm-runs))}
          :persistent {:ready-ms (:ready-ms persistent)
                       :rss-mb (:rss-mb persistent)
                       :batch-ms (:batch-ms persistent)
                       :batch-iter-ms (:batch-iter-ms persistent)
                       :optional-first-ms (get-in persistent [:optional-first :ms])
                       :optional-second-ms (get-in persistent [:optional-second :ms])}}
         :probes probes
         :raw-runs {:cold-basic cold-runs
                    :warm-basic warm-runs
                    :optional-cold-feature opt-cold-feature-runs
                    :optional-warm-cache opt-warm-runs
                    :persistent persistent}}))))

(defn run-partial-case! [blood-bin chez-bin extra-blood-args opts caps]
  (println (format "=== Case: partial (runs=%d, batches=%d) ===" (:runs opts) (:batches opts)))
  (let [blood (run-partial-runtime! :blood blood-bin extra-blood-args opts caps)
        chez (run-partial-runtime! :chez chez-bin [] opts {})]
    (when (not= (:checksums blood) (:checksums chez))
      (throw (ex-info "Cross-runtime checksum mismatch in partial case"
                      {:blood (:checksums blood) :chez (:checksums chez)})))
    (let [m-b (:metrics blood)
          m-c (:metrics chez)]
      (println (format "  %-28s Blood med=%7.2fms (p95=%7.2fms, RSS=%5.1fMB) | Chez med=%7.2fms (p95=%7.2fms, RSS=%5.1fMB)"
                       "cold-basic"
                       (get-in m-b [:cold-basic :wall-ms :median])
                       (get-in m-b [:cold-basic :wall-ms :p95])
                       (get-in m-b [:cold-basic :rss-mb :median])
                       (get-in m-c [:cold-basic :wall-ms :median])
                       (get-in m-c [:cold-basic :wall-ms :p95])
                       (get-in m-c [:cold-basic :rss-mb :median])))
      (println (format "  %-28s Blood med=%7.2fms (p95=%7.2fms, RSS=%5.1fMB) | Chez med=%7.2fms (p95=%7.2fms, RSS=%5.1fMB)"
                       "warm-basic"
                       (get-in m-b [:warm-basic :wall-ms :median])
                       (get-in m-b [:warm-basic :wall-ms :p95])
                       (get-in m-b [:warm-basic :rss-mb :median])
                       (get-in m-c [:warm-basic :wall-ms :median])
                       (get-in m-c [:warm-basic :wall-ms :p95])
                       (get-in m-c [:warm-basic :rss-mb :median])))
      (println (format "  %-28s Blood 1st=%7.3fms 2nd=%7.3fms | Chez 1st=%7.3fms 2nd=%7.3fms"
                       "optional (cold feature)"
                       (get-in m-b [:optional-cold-feature :first-use-ms :median])
                       (get-in m-b [:optional-cold-feature :second-use-ms :median])
                       (get-in m-c [:optional-cold-feature :first-use-ms :median])
                       (get-in m-c [:optional-cold-feature :second-use-ms :median])))
      (println (format "  %-28s Blood 1st=%7.3fms 2nd=%7.3fms | Chez 1st=%7.3fms 2nd=%7.3fms"
                       "optional (warm cache)"
                       (get-in m-b [:optional-warm-cache :first-use-ms :median])
                       (get-in m-b [:optional-warm-cache :second-use-ms :median])
                       (get-in m-c [:optional-warm-cache :first-use-ms :median])
                       (get-in m-c [:optional-warm-cache :second-use-ms :median])))
      (println (format "  %-28s Blood %.4fms/iter (opt 1st=%.3fms 2nd=%.3fms) | Chez %.4fms/iter (opt 1st=%.3fms 2nd=%.3fms)"
                       "persistent steady-state"
                       (get-in m-b [:persistent :batch-iter-ms :median])
                       (get-in m-b [:persistent :optional-first-ms])
                       (get-in m-b [:persistent :optional-second-ms])
                       (get-in m-c [:persistent :batch-iter-ms :median])
                       (get-in m-c [:persistent :optional-first-ms])
                       (get-in m-c [:persistent :optional-second-ms])))
      (when (seq (:findings blood))
        (binding [*out* *err*]
          (doseq [f (:findings blood)]
            (println (format "  FINDING (%s): %s - %s"
                             (name (:mode f)) (name (:code f)) (:note f)))))))
    {:case :partial
     :checksums (:checksums blood)
     :verified {:cross-runtime-checksum-match? true
                :unused-sentinel-never-loaded? true
                :blood-exact-single-init? (get-in blood [:init-traces :exact-single-init?])
                :chez-exact-single-init? (get-in chez [:init-traces :exact-single-init?])}
     :findings (:findings blood)
     :blood blood
     :chez chez}))

;; ---------------------------------------------------------------------------
;; 50k-LOC generated project case
;; ---------------------------------------------------------------------------

(defn run-50k-session!
  [dir runtime-key binary extra-args cache-dir commands timeout-sec profile-boot?]
  (let [cmd (time-wrap-cmd (into [binary] (concat extra-args ["run" "measure.clj" "42" "1"])))
        builder (ProcessBuilder. ^java.util.List cmd)
        _ (.directory builder (fs/file dir))
        env (.environment builder)
        _ (.put env "JOLT_CACHE_DIR" (str cache-dir))
        _ (.put env "JOLT_AOT_CACHE" "1")
        _ (when profile-boot? (.put env "JOLT_PROFILE_BOOT" "1"))
        t0 (System/nanoTime)
        proc (.start builder)
        err-fut (future (slurp (.getErrorStream proc)))
        stop! (fn []
                (when (.isAlive proc)
                  (process/destroy-tree {:proc proc})
                  (.destroyForcibly proc)))
        work-fut
        (future
          (try
            (with-open [out (io/reader (.getInputStream proc))
                        in (io/writer (.getOutputStream proc))]
              (let [ready (.readLine out)
                    load-ms (/ (- (System/nanoTime) t0) 1e6)]
                (when-not (= "workload-ready" ready)
                  (throw (ex-info (str "50k session exited before workload-ready (got " (pr-str ready) ")")
                                  {:runtime runtime-key :got ready})))
                (let [outputs
                      (vec
                       (for [{:keys [send expect]} commands]
                         (do
                           (.write in (str send "\n"))
                           (.flush in)
                           (let [line (.readLine out)
                                 parsed (when line (edn/read-string line))]
                             (when-not (and (vector? parsed) (= 2 (count parsed)))
                               (throw (ex-info (str "Malformed measure.clj response for " send)
                                               {:runtime runtime-key :line line})))
                             (let [[ans dt] parsed]
                               (when (and (some? expect) (not= expect ans))
                                 (throw (ex-info (str "Oracle checksum mismatch in 50k on " send)
                                                 {:runtime runtime-key :expected expect :actual ans})))
                               {:cmd send :answer ans :ms (/ (double dt) 1e6)})))))]
                  (.close in)
                  (let [exit (.waitFor proc)
                        err @err-fut]
                    (when-not (zero? exit)
                      (throw (ex-info (str "50k session exited with " exit)
                                      {:runtime runtime-key :exit exit :stderr err})))
                    (let [rss (parse-rss err)
                          boot-profile (parse-profile-boot err)
                          opt-stats (parse-opt-stats err)]
                      (cond-> {:exit exit
                               :load-ms load-ms
                               :outputs outputs
                               :stderr err}
                        rss (merge rss)
                        boot-profile (assoc :boot-profile boot-profile)
                        opt-stats (assoc :opt-stats opt-stats)))))))
            (catch Exception e
              (stop!)
              (let [err (try (deref err-fut 2000 "") (catch Exception _ ""))]
                (throw (ex-info (str "50k session failed (" (name runtime-key) "): " (ex-message e))
                                (assoc (or (ex-data e) {}) :stderr err)
                                e))))))
        res (deref work-fut (* 1000 timeout-sec) ::timeout)]
    (when (= ::timeout res)
      (stop!)
      (.waitFor proc)
      (throw (ex-info (str "50k session timed out after " timeout-sec "s")
                      {:runtime runtime-key})))
    res))

(defn run-50k-runtime!
  [proj-dir runtime-key binary extra-args {:keys [runs batches iters timeout]} expected]
  (let [{:keys [exp-1 exp-N exp-work exp-pipe]} expected]
    (fs/with-temp-dir [tmp {:prefix (str "opt-roadmap-50k-" (name runtime-key) "-")}]
      ;; 1. Cold load runs (empty JOLT_CACHE_DIR per run)
      (let [cold-runs
            (vec
             (for [i (range runs)]
               (let [cdir (fs/path tmp (str "cold-" i))]
                 (fs/create-dirs cdir)
                 (try
                   (let [r (run-50k-session! proj-dir runtime-key binary extra-args cdir
                                             [{:send "run 42 1" :expect exp-1}]
                                             timeout false)]
                     (assoc r :cache-bytes (dir-size-bytes cdir)))
                   (finally (delete-tree-safe! cdir))))))
            ;; 2. Populate shared warm cache once, then measure warm loads
            warm-cache (fs/path tmp "warm-cache")
            _ (fs/create-dirs warm-cache)
            _ (run-50k-session! proj-dir runtime-key binary extra-args warm-cache
                                [{:send "run 42 1" :expect exp-1}]
                                timeout false)
            warm-cache-bytes (dir-size-bytes warm-cache)
            warm-runs
            (vec
             (for [_ (range runs)]
               (run-50k-session! proj-dir runtime-key binary extra-args warm-cache
                                 [{:send "run 42 1" :expect exp-1}]
                                 timeout false)))
            ;; 3. Persistent steady-state session (2 warmups + gc + N batches + workers + pipelines)
            steady-cmds (vec (concat [{:send "run 42 1" :expect exp-1}
                                      {:send "run 42 1" :expect exp-1}
                                      {:send "gc" :expect :ok}]
                                     (repeat batches {:send (str "run 42 " iters) :expect exp-N})
                                     [{:send (str "workers 42 " iters) :expect exp-work}
                                      {:send "pipelines 42 5" :expect exp-pipe}]))
            steady (run-50k-session! proj-dir runtime-key binary extra-args warm-cache
                                     steady-cmds timeout false)
            outs (:outputs steady)
            batch-outs (subvec outs 3 (+ 3 batches))
            work-out (nth outs (+ 3 batches))
            pipe-out (nth outs (+ 4 batches))
            ;; 4. Untimed Blood boot-profile probes (cold + warm)
            probes
            (when (= runtime-key :blood)
              (let [p-cold-dir (fs/path tmp "probe-cold")
                    _ (fs/create-dirs p-cold-dir)
                    p-cold (run-50k-session! proj-dir :blood binary extra-args p-cold-dir
                                             [{:send "run 42 1" :expect exp-1}]
                                             timeout true)
                    p-warm (run-50k-session! proj-dir :blood binary extra-args warm-cache
                                             [{:send "run 42 1" :expect exp-1}]
                                             timeout true)]
                {:cold-boot (:boot-profile p-cold)
                 :warm-boot (:boot-profile p-warm)}))]
        {:runtime runtime-key
         :artifacts {:warm-cache-bytes warm-cache-bytes}
         :metrics
         {:cold-load {:load-ms (summarize-metric (map :load-ms cold-runs))
                      :rss-mb (summarize-metric (map :rss-mb cold-runs))
                      :cache-bytes (summarize-metric (map :cache-bytes cold-runs))}
          :warm-load {:load-ms (summarize-metric (map :load-ms warm-runs))
                      :rss-mb (summarize-metric (map :rss-mb warm-runs))}
          :steady {:load-ms (:load-ms steady)
                   :rss-mb (:rss-mb steady)
                   :iters-per-batch iters
                   :exec-batch-ms (summarize-metric (map :ms batch-outs))
                   :exec-iter-ms (summarize-metric (map #(/ (:ms %) (double iters)) batch-outs))
                   :workers-iter-ms (/ (:ms work-out) (double iters))
                   :pipelines-iter-ms (/ (:ms pipe-out) 5.0)}}
         :probes probes
         :raw-runs {:cold-load (mapv #(select-keys % [:exit :load-ms :rss-mb :rss-bytes :cache-bytes :outputs]) cold-runs)
                    :warm-load (mapv #(select-keys % [:exit :load-ms :rss-mb :rss-bytes :outputs]) warm-runs)
                    :steady (select-keys steady [:exit :load-ms :rss-mb :rss-bytes :outputs])}}))))

(defn run-50k-case! [blood-bin chez-bin extra-blood-args {:keys [preset seed runs batches iters keep-dir] :as opts}]
  (println (format "=== Case: 50k (preset=%s, seed=%d, runs=%d, batches=%d, iters=%d) ==="
                   preset seed runs batches iters))
  (let [temp-dir (when-not keep-dir (fs/create-temp-dir {:prefix "opt-roadmap-50k-proj-"}))
        proj-dir (if keep-dir (fs/path keep-dir (str "50k-" preset "-" seed)) temp-dir)]
    (try
      (fs/create-dirs proj-dir)
      (run-cmd! {:cmd ["bb" (str (fs/path gen-kit "generate.bb")) (str proj-dir)
                       "--preset" preset "--lines" "50k" "--seed" (str seed)]
                 :dir repo-root
                 :timeout-sec 120
                 :measure-rss? false
                 :label "generate-50k"})
      (let [manifest (edn/read-string (slurp (fs/file proj-dir "manifest.edn")))
            model (edn/read-string (slurp (fs/file proj-dir "model.edn")))
            expected {:exp-1 (oracle/expected model 42 1)
                      :exp-N (oracle/expected model 42 iters)
                      :exp-work (oracle/expected-workers model 42 iters)
                      :exp-pipe (oracle/expected-pipelines model 42 5)}
            _ (when-not (every? integer? (vals expected))
                (throw (ex-info "Failed to compute oracle expectations for 50k project" {:expected expected})))
            blood (run-50k-runtime! proj-dir :blood blood-bin extra-blood-args opts expected)
            chez (run-50k-runtime! proj-dir :chez chez-bin [] opts expected)
            m-b (:metrics blood)
            m-c (:metrics chez)]
        (println (format "  %-20s Blood med=%7.1fms (p95=%7.1fms, RSS=%5.1fMB) | Chez med=%7.1fms (p95=%7.1fms, RSS=%5.1fMB)"
                         "cold-load"
                         (get-in m-b [:cold-load :load-ms :median])
                         (get-in m-b [:cold-load :load-ms :p95])
                         (get-in m-b [:cold-load :rss-mb :median])
                         (get-in m-c [:cold-load :load-ms :median])
                         (get-in m-c [:cold-load :load-ms :p95])
                         (get-in m-c [:cold-load :rss-mb :median])))
        (println (format "  %-20s Blood med=%7.1fms (p95=%7.1fms, RSS=%5.1fMB) | Chez med=%7.1fms (p95=%7.1fms, RSS=%5.1fMB)"
                         "warm-load"
                         (get-in m-b [:warm-load :load-ms :median])
                         (get-in m-b [:warm-load :load-ms :p95])
                         (get-in m-b [:warm-load :rss-mb :median])
                         (get-in m-c [:warm-load :load-ms :median])
                         (get-in m-c [:warm-load :load-ms :p95])
                         (get-in m-c [:warm-load :rss-mb :median])))
        (println (format "  %-20s Blood med=%6.2fms/iter (work=%.2f, pipe=%.2f) | Chez med=%6.2fms/iter (work=%.2f, pipe=%.2f)"
                         "steady-state"
                         (get-in m-b [:steady :exec-iter-ms :median])
                         (get-in m-b [:steady :workers-iter-ms])
                         (get-in m-b [:steady :pipelines-iter-ms])
                         (get-in m-c [:steady :exec-iter-ms :median])
                         (get-in m-c [:steady :workers-iter-ms])
                         (get-in m-c [:steady :pipelines-iter-ms])))
        {:case :50k
         :project {:preset preset
                   :seed seed
                   :code-lines (:code-lines manifest)
                   :worker-namespaces (:worker-namespaces manifest)}
         :oracle-expected expected
         :verified {:oracle-verified? true}
         :blood blood
         :chez chez})
      (finally
        (when temp-dir (delete-tree-safe! temp-dir))))))

;; ---------------------------------------------------------------------------
;; EDN persistence & entry point
;; ---------------------------------------------------------------------------

(defn save-edn! [path data]
  (let [f (fs/absolutize path)]
    (fs/create-dirs (fs/parent f))
    (let [tmp (fs/create-temp-file {:dir (fs/parent f) :prefix "opt-roadmap-"})]
      (try
        (spit (str tmp) (with-out-str (pprint/pprint data)))
        (fs/move tmp f {:replace-existing true :atomic-move true})
        (finally (fs/delete-if-exists tmp))))))

(defn -main [& args]
  (let [opts (try (parse-args args)
                  (catch Exception e
                    (binding [*out* *err*] (println "Argument error:" (ex-message e)))
                    ::arg-error))]
    (cond
      (= ::arg-error opts) 2
      (:help opts) (do (println usage) 0)
      :else
      (let [started-at (str (java.time.Instant/now))
            out-path (:out opts)]
        (try
          (let [blood-bin (resolve-binary (:blood opts) "Blood Jolt")
                chez-bin (resolve-binary (:chez opts) "Chez Jolt")
                caps (probe-blood-capabilities blood-bin)
                wave (resolve-wave-flags opts caps)
                extra-blood-args (:extra-blood-args wave)
                case-sel (:case opts)
                cases (cond-> {}
                        (#{"partial" "all"} case-sel)
                        (assoc :partial (run-partial-case! blood-bin chez-bin extra-blood-args opts caps))

                        (#{"50k" "all"} case-sel)
                        (assoc :50k (run-50k-case! blood-bin chez-bin extra-blood-args opts)))
                report {:schema-version 1
                        :status :ok
                        :timestamp started-at
                        :host (host-metadata)
                        :toolchain (toolchain-metadata blood-bin chez-bin)
                        :options (assoc opts :blood blood-bin :chez chez-bin
                                        :baseline-mode? (:baseline-mode? wave))
                        :capabilities caps
                        :wave-flags (:flags wave)
                        :cases cases}]
            (when out-path
              (save-edn! out-path report)
              (println "Wrote EDN report to" out-path))
            0)
          (catch Exception e
            (let [err-report {:schema-version 1
                              :status :error
                              :timestamp started-at
                              :error (ex-message e)
                              :details (ex-data e)}]
              (when out-path
                (try (save-edn! out-path err-report) (catch Exception _ nil)))
              (binding [*out* *err*]
                (println "ERROR:" (ex-message e))
                (when (seq (ex-data e))
                  (println "DETAILS:" (pr-str (ex-data e))))))
            1))))))

(when (= (fs/absolutize *file*)
         (some-> (System/getProperty "babashka.file") fs/absolutize))
  (System/exit (apply -main *command-line-args*)))
