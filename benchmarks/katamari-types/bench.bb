#!/usr/bin/env bb
;; Reproducible differential probe & benchmark harness for Issue #51.
;; Usage: bb benchmarks/katamari-types/bench.bb

(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def repo-root (-> *file* fs/file fs/canonicalize fs/parent fs/parent fs/parent str))
(def jolt-bin (str (fs/path repo-root "target/blood-jolt/jolt")))
(def lcljs-bin (str (fs/path repo-root "light-cljs/target/light-cljs")))
(def probe-file (str (fs/path repo-root "benchmarks/katamari-types/jvm_interop_probe.clj")))
(def ir-ok-file (str (fs/path repo-root "benchmarks/katamari-types/jolt_ir_visitor.cljc")))
(def ir-bad-file (str (fs/path repo-root "benchmarks/katamari-types/jolt_ir_visitor_broken.cljc")))
(def contracts-file (str (fs/path repo-root "benchmarks/katamari-types/contracts_shared.cljc")))

(def failures (atom []))

(defn check! [cond? msg]
  (when-not cond?
    (swap! failures conj msg)
    (binding [*out* *err*]
      (println (str "FAIL: " msg)))))

(defn sh-ms [& cmd]
  (let [[opts args] (if (map? (first cmd)) [(first cmd) (rest cmd)] [{} cmd])
        t0 (System/nanoTime)
        res (apply p/shell (merge {:out :string :err :string :continue true} opts) args)
        dt-ms (/ (double (- (System/nanoTime) t0)) 1e6)]
    (assoc res :ms dt-ms)))

(defn parse-rss-mb [err-text]
  (cond
    ;; macOS `/usr/bin/time -l`: bytes
    (re-find #"(\d+)\s+maximum resident set size" err-text)
    (let [[_ b] (re-find #"(\d+)\s+maximum resident set size" err-text)]
      (/ (double (Long/parseLong b)) (* 1024.0 1024.0)))
    ;; Linux `/usr/bin/time -v`: kilobytes
    (re-find #"Maximum resident set size \(kbytes\):\s+(\d+)" err-text)
    (let [[_ kb] (re-find #"Maximum resident set size \(kbytes\):\s+(\d+)" err-text)]
      (/ (double (Long/parseLong kb)) 1024.0))
    :else nil))

(def macos? (str/includes? (str/lower-case (System/getProperty "os.name")) "mac"))

(defn sh-ms-rss [& cmd]
  (let [[opts args] (if (map? (first cmd)) [(first cmd) (rest cmd)] [{} cmd])
        time-args (if macos? (concat ["/usr/bin/time" "-l"] args) (concat ["/usr/bin/time" "-v"] args))
        t0 (System/nanoTime)
        res (apply p/shell (merge {:out :string :err :string :continue true} opts) time-args)
        dt-ms (/ (double (- (System/nanoTime) t0)) 1e6)]
    (assoc res :ms dt-ms :rss-mb (parse-rss-mb (:err res)))))

(defn median [xs]
  (let [s (sort xs) n (count s)]
    (if (odd? n) (nth s (quot n 2))
        (/ (+ (nth s (dec (quot n 2))) (nth s (quot n 2))) 2.0))))

(defn count-matches [s pat]
  (count (re-seq pat (or s ""))))

(defn strip-fn-defs [js name]
  ;; Remove `function rt$<name>(...)` header occurrences and property/export references,
  ;; counting actual call sites `rt$<name>(`.
  (let [re (re-pattern (str "(?<!function )\\brt\\$" name "\\("))]
    (count (re-seq re (or js "")))))

(defn find-jbc1-files [dir]
  (if (fs/exists? dir)
    (->> (fs/glob dir "**.jbc1") (map str) sort vec)
    []))

(defn read-mtimes [paths]
  (into {} (for [p paths] [p (str (fs/last-modified-time p))])))

(defn backdate-mtimes! [paths seconds]
  (let [t (.minusSeconds (java.time.Instant/now) seconds)]
    (doseq [p paths]
      (fs/set-last-modified-time p t))))

(defn run-jvm-interop-section []
  (println "=== 1. JVM Interop Differential Probe ===")
  (let [jvm (sh-ms "clojure" "-M" probe-file)
        bj  (sh-ms jolt-bin probe-file)
        jvm-amb (sh-ms "clojure" "-M" "-e" "(str (.append (StringBuilder.) (byte 97)))")
        bj-amb  (sh-ms jolt-bin "-e" "(str (.append (StringBuilder.) (byte 97)))")
        jvm-warns (count-matches (:err jvm) #"Reflection warning")
        bj-warns  (count-matches (:err bj) #"Reflection warning")
        cache-dir (str (fs/create-temp-dir {:prefix "kt-cache-"}))
        ns-dir (str (fs/create-temp-dir {:prefix "kt-ns-"}))
        _ (fs/create-dirs (fs/path ns-dir "demo"))
        _ (spit (str (fs/path ns-dir "demo/probe.clj"))
                (str/replace (slurp probe-file) "(ns jvm-interop-probe)" "(ns demo.probe)"))
        cold-res (sh-ms-rss {:extra-env {"JOLT_CACHE_DIR" cache-dir "JOLT_AOT_CACHE" "1"}}
                          jolt-bin "--source-paths" ns-dir "-e" "(require 'demo.probe)")
        jbc1-files (find-jbc1-files cache-dir)
        _ (when (seq jbc1-files) (backdate-mtimes! jbc1-files 10))
        mtimes-before (read-mtimes jbc1-files)
        warm-runs (vec (for [_ (range 5)]
                         (sh-ms {:extra-env {"JOLT_CACHE_DIR" cache-dir "JOLT_AOT_CACHE" "1"}}
                                jolt-bin "--source-paths" ns-dir "-e" "(require 'demo.probe)")))
        warm-res (first warm-runs)
        warm-med-ms (median (map :ms warm-runs))
        mtimes-after (read-mtimes (find-jbc1-files cache-dir))
        mtime-unchanged? (and (seq jbc1-files) (= mtimes-before mtimes-after))
        cold-warns (count-matches (:err cold-res) #"Reflection warning")
        warm-warns (count-matches (:err warm-res) #"Reflection warning")
        bj-probe-rss (:rss-mb (sh-ms-rss jolt-bin probe-file))
        bj-exp-rss (:rss-mb (sh-ms-rss jolt-bin "explain" ir-bad-file))
        _ (fs/delete-tree cache-dir)
        _ (fs/delete-tree ns-dir)]
    (println (format "  JVM stdout:        %s (exit %d, %.1f ms, reflection warnings: %d)"
                     (str/trim (:out jvm)) (:exit jvm) (:ms jvm) jvm-warns))
    (println (format "  Blood Jolt stdout: %s (exit %d, %.1f ms, reflection warnings: %d, peak RSS: %.1f MB)"
                     (str/trim (:out bj)) (:exit bj) (:ms bj) bj-warns (double (or bj-probe-rss 0.0))))
    (println (format "  Blood Jolt explain peak RSS: %.1f MB" (double (or bj-exp-rss 0.0))))
    (println (format "  Stdout parity:     %s" (= (str/trim (:out jvm)) (str/trim (:out bj)))))
    (println (format "  Ambiguous (byte 97): JVM exit=%d (%s) | Blood Jolt exit=%d (%s)"
                     (:exit jvm-amb)
                     (str/trim (str/replace (:err jvm-amb) #"\s+" " "))
                     (:exit bj-amb)
                     (str/trim (str/replace (:err bj-amb) #"\s+" " "))))
    (println (format "  Warm JBC1 cache:   files=%d mtime_unchanged=%s cold=%.1f ms (RSS %.1f MB) warm_med=%.1f ms cold_exit=%d warm_exit=%d cold_warns=%d warm_warns=%d"
                     (count jbc1-files) mtime-unchanged? (:ms cold-res) (double (or (:rss-mb cold-res) 0.0)) warm-med-ms (:exit cold-res) (:exit warm-res) cold-warns warm-warns))
    (println (format "  Blood Jolt startup (cold -e 1): %.1f ms"
                     (median (for [_ (range 5)] (:ms (sh-ms jolt-bin "-e" "1"))))))
    (println (format "  jvm_signatures.blood size: %d bytes"
                     (fs/size (fs/path repo-root "blood-jolt/src/comp/jvm_signatures.blood"))))
    (check! (zero? (:exit jvm)) "JVM probe exited non-zero")
    (check! (zero? (:exit bj)) "Blood Jolt probe exited non-zero")
    (check! (= (str/trim (:out jvm)) (str/trim (:out bj))) "JVM vs Blood Jolt probe stdout mismatch")
    (check! (= jvm-warns 3) (str "Expected 3 JVM reflection warnings, got " jvm-warns))
    (check! (= bj-warns 3) (str "Expected 3 Blood Jolt reflection warnings, got " bj-warns))
    (check! (= jvm-warns bj-warns) "JVM vs Blood Jolt reflection warning count mismatch")
    (check! (not (zero? (:exit jvm-amb))) "JVM (byte 97) unexpectedly succeeded")
    (check! (not (zero? (:exit bj-amb))) "Blood Jolt (byte 97) unexpectedly succeeded")
    (check! (zero? (:exit cold-res)) (str "Cold cache require failed: " (:err cold-res)))
    (check! (zero? (:exit warm-res)) (str "Warm cache require failed: " (:err warm-res)))
    (check! (seq jbc1-files) "Expected at least one .jbc1 cache file after cold require")
    (check! mtime-unchanged? "Expected .jbc1 cache mtimes to remain unchanged on warm require (real cache hit)")
    (check! (= cold-warns 3) (str "Expected 3 cold cache warnings, got " cold-warns))
    (check! (= warm-warns 3) (str "Expected 3 warm cache warnings, got " warm-warns))))

(defn cli-parity? [bj-out lc-out]
  (let [b (str/trim bj-out)
        l (str/trim lc-out)]
    (or (= b l) (= (str b "\nnil") l))))

(defn run-shared-contracts-section []
  (println "\n=== 2. Shared Contracts & Jolt IR Visitor ===")
  (let [bj-c (sh-ms jolt-bin contracts-file)
        lc-c (sh-ms lcljs-bin contracts-file)
        bj-ir (sh-ms jolt-bin ir-ok-file)
        lc-ir (sh-ms lcljs-bin ir-ok-file)
        bj-exp (sh-ms jolt-bin "explain" ir-bad-file)
        lc-exp (sh-ms lcljs-bin "explain" ir-bad-file)
        bj-exp-txt (str (:out bj-exp) "\n" (:err bj-exp))
        lc-exp-txt (str (:out lc-exp) "\n" (:err lc-exp))]
    (println (format "  contracts_shared.cljc: Blood Jolt=%s (exit %d) | light-cljs=%s (exit %d)"
                     (str/trim (:out bj-c)) (:exit bj-c) (str/trim (:out lc-c)) (:exit lc-c)))
    (println (format "  jolt_ir_visitor.cljc:  Blood Jolt=%s (exit %d) | light-cljs=%s (exit %d)"
                     (str/trim (:out bj-ir)) (:exit bj-ir) (str/trim (:out lc-ir)) (:exit lc-ir)))
    (println (format "  broken :argv explain:  Blood Jolt exit=%d mentions :args=%s make-invoke=%s count-invoke-args=%s | light-cljs exit=%d mentions :args=%s make-invoke=%s count-invoke-args=%s"
                     (:exit bj-exp)
                     (str/includes? bj-exp-txt ":args")
                     (str/includes? bj-exp-txt "make-invoke")
                     (str/includes? bj-exp-txt "count-invoke-args")
                     (:exit lc-exp)
                     (str/includes? lc-exp-txt ":args")
                     (str/includes? lc-exp-txt "make-invoke")
                     (str/includes? lc-exp-txt "count-invoke-args")))
    (check! (zero? (:exit bj-c)) (str "Blood Jolt contracts_shared failed: " (:err bj-c)))
    (check! (zero? (:exit lc-c)) (str "light-cljs contracts_shared failed: " (:err lc-c)))
    (check! (= (str/trim (:out bj-c)) "[\"0.1.0\" true false false false :rejected [\"A\" \"B\"] \"A\"]")
            (str "Unexpected Blood Jolt contracts_shared output: " (str/trim (:out bj-c))))
    (check! (cli-parity? (:out bj-c) (:out lc-c)) "contracts_shared parity mismatch")
    (check! (zero? (:exit bj-ir)) (str "Blood Jolt jolt_ir_visitor failed: " (:err bj-ir)))
    (check! (zero? (:exit lc-ir)) (str "light-cljs jolt_ir_visitor failed: " (:err lc-ir)))
    (check! (= (str/trim (:out bj-ir)) "[2 1]")
            (str "Unexpected Blood Jolt jolt_ir_visitor output: " (str/trim (:out bj-ir))))
    (check! (cli-parity? (:out bj-ir) (:out lc-ir)) "jolt_ir_visitor parity mismatch")
    (check! (str/includes? bj-exp-txt ":args") "Blood Jolt explain missing :args")
    (check! (str/includes? bj-exp-txt "make-invoke") "Blood Jolt explain missing make-invoke")
    (check! (str/includes? bj-exp-txt "count-invoke-args") "Blood Jolt explain missing count-invoke-args")
    (check! (str/includes? lc-exp-txt ":args") "light-cljs explain missing :args")
    (check! (str/includes? lc-exp-txt "make-invoke") "light-cljs explain missing make-invoke")
    (check! (str/includes? lc-exp-txt "count-invoke-args") "light-cljs explain missing count-invoke-args")))

(def pipeline-src
  "(defn event [x]
  (if (string? x)
    {:kind :label :value x}
    {:kind :sample :value (bit-and (long x) 1023)}))
(defn label? [e] (= :label (:kind e)))
(defn label-lengths [xs]
  (->> xs (mapv event) (filterv label?) (mapv (fn [e] (count (:value e))))))
(let [sample-in [42 \"one\" \"xy\" -1 \"\"]
      bench-in [42 \"one\" \"xy\" -1 \"\" 7 \"hello\" 99 \"a\" \"bcde\" 0 \"\" 512 \"katamari\" 13 \"z\"
                42 \"one\" \"xy\" -1 \"\" 7 \"hello\" 99 \"a\" \"bcde\" 0 \"\" 512 \"katamari\" 13 \"z\"]]
  (set! js/__ktOut (pr-str (label-lengths sample-in)))
  (set! js/__ktBenchOut (pr-str (label-lengths bench-in)))
  (set! js/__ktBenchSum (fn [v] (reduce + 0 v)))
  (set! js/__ktBench (fn [] (label-lengths bench-in))))")

(def dispatch-only-src
  (str/replace pipeline-src "(count (:value e))" "(.-length (:value e))"))

(def per-key-union-src
  (str/replace
   pipeline-src
   "(defn event [x]\n  (if (string? x)\n    {:kind :label :value x}\n    {:kind :sample :value (bit-and (long x) 1023)}))"
   "(defn event [x]\n  (let [k (if (string? x) :label :sample)\n        v (if (string? x) x (bit-and (long x) 1023))]\n    {:kind k :value v}))"))

(defn run-light-cljs-matrix []
  (println "\n=== 3. light-cljs Pipeline Comparison Matrix ===")
  (let [tmp (str (fs/create-temp-dir {:prefix "kt-lcljs-bench-"}))
        src-file (str (fs/path tmp "pipe.cljs"))
        disp-src-file (str (fs/path tmp "pipe_disp.cljs"))
        union-src-file (str (fs/path tmp "pipe_union.cljs"))
        noinf-js (str (fs/path tmp "noinf.js"))
        stock-js (str (fs/path tmp "stock.js"))
        disp-js  (str (fs/path tmp "disp.js"))
        union-js (str (fs/path tmp "union.js"))
        opt-js   (str (fs/path tmp "opt.js"))
        driver-js (str (fs/path tmp "driver.mjs"))
        warm-src-dir (str (fs/path tmp "src"))
        warm-cache-dir (str (fs/path tmp "cache"))]
    (try
      (spit src-file pipeline-src)
      (spit disp-src-file dispatch-only-src)
      (spit union-src-file per-key-union-src)
      (fs/create-dirs (fs/path warm-src-dir "demo"))
      (spit (str (fs/path warm-src-dir "demo/pipe.cljs"))
            (str "(ns demo.pipe)\n" pipeline-src))
      (let [noinf-runs (vec (for [_ (range 5)] (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" "--no-katamari-infer" src-file)))
            stock-runs (vec (for [_ (range 5)] (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" "--no-katamari-opt" src-file)))
            opt-runs   (vec (for [_ (range 5)] (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" src-file)))
            noinf-c (first noinf-runs)
            stock-c (first stock-runs)
            opt-c   (first opt-runs)
            noinf-ms (median (map :ms noinf-runs))
            stock-ms (median (map :ms stock-runs))
            opt-ms   (median (map :ms opt-runs))
            noinf-rss (:rss-mb (sh-ms-rss lcljs-bin "debug" "compile" "--optimize" "advanced" "--no-katamari-infer" src-file))
            stock-rss (:rss-mb (sh-ms-rss lcljs-bin "debug" "compile" "--optimize" "advanced" "--no-katamari-opt" src-file))
            opt-rss   (:rss-mb (sh-ms-rss lcljs-bin "debug" "compile" "--optimize" "advanced" src-file))
            disp-c  (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" "--no-katamari-opt" disp-src-file)
            union-c (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" union-src-file)
            stock-pseudo (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" "--pseudo-names" "--no-katamari-opt" src-file)
            disp-pseudo  (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" "--pseudo-names" "--no-katamari-opt" disp-src-file)
            union-pseudo (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" "--pseudo-names" union-src-file)
            opt-pseudo   (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" "--pseudo-names" src-file)
            warm-cold (sh-ms lcljs-bin "release" "--entry" "demo.pipe" "--source-paths" warm-src-dir "--cache-dir" warm-cache-dir)
            warm-cache-files (if (fs/exists? warm-cache-dir) (vec (fs/glob warm-cache-dir "**")) [])
            warm-runs (vec (for [_ (range 5)] (sh-ms lcljs-bin "release" "--entry" "demo.pipe" "--source-paths" warm-src-dir "--cache-dir" warm-cache-dir)))
            warm-med-ms (median (map :ms warm-runs))
            noinf-txt (if (zero? (:exit noinf-c)) (:out noinf-c) "")
            stock-txt (if (zero? (:exit stock-c)) (:out stock-c) "")
            disp-txt  (if (zero? (:exit disp-c)) (:out disp-c) "")
            union-txt (if (zero? (:exit union-c)) (:out union-c) "")
            opt-txt   (if (zero? (:exit opt-c)) (:out opt-c) "")
            stock-pseudo-txt (if (zero? (:exit stock-pseudo)) (:out stock-pseudo) "")
            disp-pseudo-txt  (if (zero? (:exit disp-pseudo)) (:out disp-pseudo) "")
            union-pseudo-txt (if (zero? (:exit union-pseudo)) (:out union-pseudo) "")
            opt-pseudo-txt   (if (zero? (:exit opt-pseudo)) (:out opt-pseudo) "")]
        (check! (zero? (:exit noinf-c)) (str "no-infer compile failed: " (:err noinf-c)))
        (check! (zero? (:exit stock-c)) (str "stock compile failed: " (:err stock-c)))
        (check! (zero? (:exit disp-c)) (str "dispatch-only compile failed: " (:err disp-c)))
        (check! (zero? (:exit union-c)) (str "per-key-union compile failed: " (:err union-c)))
        (check! (zero? (:exit opt-c)) (str "opt compile failed: " (:err opt-c)))
        (check! (zero? (:exit stock-pseudo)) (str "stock pseudo-names compile failed: " (:err stock-pseudo)))
        (check! (zero? (:exit disp-pseudo)) (str "dispatch-only pseudo-names compile failed: " (:err disp-pseudo)))
        (check! (zero? (:exit union-pseudo)) (str "per-key-union pseudo-names compile failed: " (:err union-pseudo)))
        (check! (zero? (:exit opt-pseudo)) (str "opt pseudo-names compile failed: " (:err opt-pseudo)))
        (check! (= noinf-txt stock-txt) "--no-katamari-infer JS did not match --no-katamari-opt byte-for-byte")
        (check! (zero? (:exit warm-cold)) (str "light-cljs warm-cache cold release failed: " (:err warm-cold)))
        (check! (seq warm-cache-files) "Expected light-cljs --cache-dir to be populated after cold release")
        (check! (every? #(zero? (:exit %)) warm-runs) "light-cljs warm-cache release failed")
        (check! (every? #(= (:out warm-cold) (:out %)) warm-runs) "light-cljs warm-cache release stdout mismatch")
        (when (zero? (:exit noinf-c)) (spit noinf-js noinf-txt))
        (when (zero? (:exit stock-c)) (spit stock-js stock-txt))
        (when (zero? (:exit disp-c)) (spit disp-js disp-txt))
        (when (zero? (:exit union-c)) (spit union-js union-txt))
        (when (zero? (:exit opt-c)) (spit opt-js opt-txt))
        (println (format "  no-infer (--no-katamari-infer):    exit=%d med=%.1f ms RSS=%.1f MB js=%d bytes eq_no_opt=%s"
                         (:exit noinf-c) noinf-ms (double (or noinf-rss 0.0)) (count noinf-txt) (= noinf-txt stock-txt)))
        (println (format "  stock (--no-katamari-opt):         exit=%d med=%.1f ms (infer_overhead=%.1f ms) RSS=%.1f MB js=%d bytes calls(countSite=%d bufToVector=%d bufFiltervInPlace=%d bufMapv=%d) .length=%d"
                         (:exit stock-c) stock-ms (- stock-ms noinf-ms) (double (or stock-rss 0.0)) (count stock-txt)
                         (strip-fn-defs stock-pseudo-txt "countSite")
                         (strip-fn-defs stock-pseudo-txt "bufToVector")
                         (strip-fn-defs stock-pseudo-txt "bufFiltervInPlace")
                         (strip-fn-defs stock-pseudo-txt "bufMapv")
                         (count-matches stock-txt #"\.length")))
        (println (format "  dispatch-only (.-length, no-opt):  exit=%d compile=%.1f ms js=%d bytes calls(countSite=%d bufToVector=%d bufFiltervInPlace=%d bufMapv=%d) .length=%d"
                         (:exit disp-c) (:ms disp-c) (count disp-txt)
                         (strip-fn-defs disp-pseudo-txt "countSite")
                         (strip-fn-defs disp-pseudo-txt "bufToVector")
                         (strip-fn-defs disp-pseudo-txt "bufFiltervInPlace")
                         (strip-fn-defs disp-pseudo-txt "bufMapv")
                         (count-matches disp-txt #"\.length")))
        (println (format "  per-key-union (opt, uncorrelated): exit=%d compile=%.1f ms js=%d bytes calls(countSite=%d bufToVector=%d bufFiltervInPlace=%d bufMapv=%d) .length=%d"
                         (:exit union-c) (:ms union-c) (count union-txt)
                         (strip-fn-defs union-pseudo-txt "countSite")
                         (strip-fn-defs union-pseudo-txt "bufToVector")
                         (strip-fn-defs union-pseudo-txt "bufFiltervInPlace")
                         (strip-fn-defs union-pseudo-txt "bufMapv")
                         (count-matches union-txt #"\.length")))
        (println (format "  katamari opt:                      exit=%d med=%.1f ms RSS=%.1f MB js=%d bytes calls(countSite=%d bufToVector=%d bufFiltervInPlace=%d bufMapv=%d) .length=%d"
                         (:exit opt-c) opt-ms (double (or opt-rss 0.0)) (count opt-txt)
                         (strip-fn-defs opt-pseudo-txt "countSite")
                         (strip-fn-defs opt-pseudo-txt "bufToVector")
                         (strip-fn-defs opt-pseudo-txt "bufFiltervInPlace")
                         (strip-fn-defs opt-pseudo-txt "bufMapv")
                         (count-matches opt-txt #"\.length")))
        (println (format "  light-cljs warm release (--cache-dir): cache_entries=%d cold=%.1f ms warm_med=%.1f ms cold_exit=%d"
                         (count warm-cache-files) (:ms warm-cold) warm-med-ms (:exit warm-cold)))
        (when (and (zero? (:exit stock-pseudo)) (zero? (:exit disp-pseudo)) (zero? (:exit union-pseudo)) (zero? (:exit opt-pseudo)))
          (check! (= 1 (strip-fn-defs stock-pseudo-txt "countSite")) "Expected rt$countSite call site == 1 in stock pseudo-names JS")
          (check! (zero? (strip-fn-defs stock-pseudo-txt "bufToVector")) "Expected rt$bufToVector call site == 0 in stock pseudo-names JS")
          (check! (zero? (strip-fn-defs disp-pseudo-txt "countSite")) "Expected rt$countSite call site == 0 in dispatch-only pseudo-names JS")
          (check! (zero? (strip-fn-defs disp-pseudo-txt "bufToVector")) "Expected rt$bufToVector call site == 0 in dispatch-only pseudo-names JS")
          (check! (zero? (strip-fn-defs disp-pseudo-txt "bufFiltervInPlace")) "Expected rt$bufFiltervInPlace call site == 0 in dispatch-only pseudo-names JS")
          (check! (= 1 (strip-fn-defs union-pseudo-txt "countSite")) "Expected rt$countSite call site == 1 in per-key-union pseudo-names JS")
          (check! (zero? (strip-fn-defs opt-pseudo-txt "countSite")) "Expected rt$countSite call site == 0 in katamari opt pseudo-names JS")
          (check! (>= (strip-fn-defs opt-pseudo-txt "bufToVector") 1) "Expected rt$bufToVector call site >= 1 in katamari opt pseudo-names JS")
          (check! (>= (strip-fn-defs opt-pseudo-txt "bufFiltervInPlace") 1) "Expected rt$bufFiltervInPlace call site >= 1 in katamari opt pseudo-names JS")
          (check! (>= (strip-fn-defs opt-pseudo-txt "bufMapv") 1) "Expected rt$bufMapv call site >= 1 in katamari opt pseudo-names JS"))
        (when (and (zero? (:exit stock-c)) (zero? (:exit disp-c)) (zero? (:exit union-c)) (zero? (:exit opt-c)))
          (spit driver-js
                "import fs from 'node:fs';
import { performance } from 'node:perf_hooks';
const jsPath = process.argv[2];
const code = fs.readFileSync(jsPath, 'utf8');
const fn = new Function(code);
globalThis.__ktOut = undefined;
globalThis.__ktBenchOut = undefined;
globalThis.__ktBenchSum = undefined;
globalThis.__ktBench = undefined;
fn();
if (globalThis.__ktOut !== '[3 2 0]') {
  console.error('unexpected output:', globalThis.__ktOut);
  process.exit(1);
}
const expectedBenchOut = '[3 2 0 5 1 4 0 8 1 3 2 0 5 1 4 0 8 1]';
if (globalThis.__ktBenchOut !== expectedBenchOut) {
  console.error('unexpected bench output:', globalThis.__ktBenchOut);
  process.exit(1);
}
const expectedBenchSum = 48;
const times = [];
let sink = 0;
let last = null;
for (let w = 0; w < 200; w++) { last = globalThis.__ktBench(); if (last == null) process.exit(2); sink += 1; }
if (globalThis.__ktBenchSum(last) !== expectedBenchSum) {
  console.error('unexpected warmup bench sum:', globalThis.__ktBenchSum(last));
  process.exit(1);
}
for (let r = 0; r < 7; r++) {
  const t0 = performance.now();
  for (let it = 0; it < 2000; it++) { last = globalThis.__ktBench(); if (last == null) process.exit(2); sink += 1; }
  times.push(performance.now() - t0);
}
const benchOut = globalThis.__ktBenchSum(last);
if (benchOut !== expectedBenchSum) {
  console.error('unexpected timed bench sum:', benchOut);
  process.exit(1);
}
const allocPerCall = [];
for (let r = 0; r < 5; r++) {
  globalThis.gc();
  const h0 = process.memoryUsage().heapUsed;
  for (let it = 0; it < 200; it++) { last = globalThis.__ktBench(); if (last == null) process.exit(2); sink += 1; }
  allocPerCall.push((process.memoryUsage().heapUsed - h0) / 200);
}
if (globalThis.__ktBenchSum(last) !== expectedBenchSum) {
  console.error('unexpected alloc bench sum:', globalThis.__ktBenchSum(last));
  process.exit(1);
}
times.sort((a, b) => a - b);
allocPerCall.sort((a, b) => a - b);
console.log(JSON.stringify({
  out: globalThis.__ktOut,
  bench: benchOut,
  median_ms: Number(times[Math.floor(times.length / 2)].toFixed(3)),
  alloc_b_per_call: Math.round(allocPerCall[Math.floor(allocPerCall.length / 2)]),
  sink
}));")
          (let [s-run (sh-ms "node" "--expose-gc" driver-js stock-js)
                d-run (sh-ms "node" "--expose-gc" driver-js disp-js)
                u-run (sh-ms "node" "--expose-gc" driver-js union-js)
                o-run (sh-ms "node" "--expose-gc" driver-js opt-js)]
            (println (format "  Node 32-elem (2000x): stock=%s (exit %d) | dispatch-only=%s (exit %d) | per-key-union=%s (exit %d) | opt=%s (exit %d)"
                             (str/trim (:out s-run)) (:exit s-run)
                             (str/trim (:out d-run)) (:exit d-run)
                             (str/trim (:out u-run)) (:exit u-run)
                             (str/trim (:out o-run)) (:exit o-run)))
            (check! (zero? (:exit s-run)) (str "stock Node run failed: " (:err s-run)))
            (check! (zero? (:exit d-run)) (str "dispatch-only Node run failed: " (:err d-run)))
            (check! (zero? (:exit u-run)) (str "per-key-union Node run failed: " (:err u-run)))
            (check! (zero? (:exit o-run)) (str "opt Node run failed: " (:err o-run))))))
      (finally
        (fs/delete-tree tmp)))))

(defn run-ir-visitor-matrix []
  (println "\n=== 4. light-cljs Jolt IR Visitor Comparison ===")
  (let [tmp (str (fs/create-temp-dir {:prefix "kt-ir-bench-"}))
        src-file (str (fs/path tmp "visitor.cljs"))
        stock-js (str (fs/path tmp "stock.js"))
        opt-js   (str (fs/path tmp "opt.js"))
        driver-js (str (fs/path tmp "driver.mjs"))
        base-src (slurp ir-ok-file)
        bench-src (-> base-src
                      (str/replace #"\(ns\s+[^\)]+\)\s*" "")
                      (str/replace
                       "(prn (count-invoke-args nodes))"
                       "(let [big-nodes (vec (apply concat (repeat 8 nodes)))]
  (set! js/__ktOut (pr-str (count-invoke-args nodes)))
  (set! js/__ktBench (fn [] (reduce + 0 (count-invoke-args big-nodes)))))"))]
    (try
      (spit src-file bench-src)
      (let [noinf-c (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" "--no-katamari-infer" src-file)
            stock-c (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" "--no-katamari-opt" src-file)
            opt-c   (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" src-file)
            noinf-txt (if (zero? (:exit noinf-c)) (:out noinf-c) "")
            stock-txt (if (zero? (:exit stock-c)) (:out stock-c) "")
            opt-txt   (if (zero? (:exit opt-c)) (:out opt-c) "")]
        (check! (zero? (:exit noinf-c)) (str "ir visitor no-infer compile failed: " (:err noinf-c)))
        (check! (zero? (:exit stock-c)) (str "ir visitor stock compile failed: " (:err stock-c)))
        (check! (zero? (:exit opt-c)) (str "ir visitor opt compile failed: " (:err opt-c)))
        (check! (= noinf-txt stock-txt) "ir visitor --no-katamari-infer JS did not match --no-katamari-opt byte-for-byte")
        (when (zero? (:exit stock-c)) (spit stock-js stock-txt))
        (when (zero? (:exit opt-c)) (spit opt-js opt-txt))
        (println (format "  no-infer (--no-katamari-infer): exit=%d compile=%.1f ms js=%d bytes eq_no_opt=%s"
                         (:exit noinf-c) (:ms noinf-c) (count noinf-txt) (= noinf-txt stock-txt)))
        (println (format "  stock (--no-katamari-opt):      exit=%d compile=%.1f ms js=%d bytes"
                         (:exit stock-c) (:ms stock-c) (count stock-txt)))
        (println (format "  katamari opt:                   exit=%d compile=%.1f ms js=%d bytes"
                         (:exit opt-c) (:ms opt-c) (count opt-txt)))
        (when (and (zero? (:exit stock-c)) (zero? (:exit opt-c)))
          (spit driver-js
                "import fs from 'node:fs';
import { performance } from 'node:perf_hooks';
const jsPath = process.argv[2];
const code = fs.readFileSync(jsPath, 'utf8');
const fn = new Function(code);
globalThis.__ktOut = undefined;
globalThis.__ktBench = undefined;
fn();
if (globalThis.__ktOut !== '[2 1]') {
  console.error('unexpected output:', globalThis.__ktOut);
  process.exit(1);
}
const benchOut = globalThis.__ktBench();
if (benchOut !== 24) {
  console.error('unexpected bench output:', benchOut);
  process.exit(1);
}
const times = [];
let sink = 0;
for (let w = 0; w < 200; w++) { sink += globalThis.__ktBench(); }
for (let r = 0; r < 7; r++) {
  const t0 = performance.now();
  for (let it = 0; it < 2000; it++) { sink += globalThis.__ktBench(); }
  times.push(performance.now() - t0);
}
times.sort((a, b) => a - b);
console.log(JSON.stringify({ out: globalThis.__ktOut, bench: benchOut, median_ms: Number(times[Math.floor(times.length / 2)].toFixed(3)), sink }));")
          (let [s-run (sh-ms "node" driver-js stock-js)
                o-run (sh-ms "node" driver-js opt-js)]
            (println (format "  Node 24-node (2000x): stock=%s (exit %d) | opt=%s (exit %d)"
                             (str/trim (:out s-run)) (:exit s-run)
                             (str/trim (:out o-run)) (:exit o-run)))
            (check! (zero? (:exit s-run)) (str "ir visitor stock Node run failed: " (:err s-run)))
            (check! (zero? (:exit o-run)) (str "ir visitor opt Node run failed: " (:err o-run))))))
      (finally
        (fs/delete-tree tmp)))))

(defn run-blood-jolt-tier2-section []
  (println "\n=== 5. Blood Jolt Tier 2 entry_kw_facts Probe ===")
  (let [tmp (str (fs/create-temp-dir {:prefix "kt-t2-"}))
        cache-dir (str (fs/path tmp "jolt-cache"))
        src-file (str (fs/path tmp "t2.clj"))
        src "(ns kt.tier2.probe (:require [katamari.types :as t]))
(t/def Rec [:map [:n :int]])
(defn sum-n {::t/sig [:-> Rec :int]} [r]
  (loop [i 0 acc 0]
    (if (< i 50000)
      (recur (inc i) (+ acc (:n r)))
      acc)))
(let [r {:n 41}
      s (+ (sum-n r) (sum-n r))
      bad (try (sum-n {:n \"bad\"}) (catch Exception _ :rejected))]
  (prn [s bad]))"
        parse-stat (fn [text k]
                     (when-let [m (re-find (re-pattern (str "\\b" k "=(\\d+)")) text)]
                       (Long/parseLong (second m))))]
    (try
      (spit src-file src)
      (let [t2-on  (sh-ms {:extra-env {"JOLT_TIER2_THRESHOLD" "1"
                                       "JOLT_CACHE_DIR" cache-dir}} jolt-bin "--stats" src-file)
            t2-off (sh-ms {:extra-env {"JOLT_CACHE_DIR" cache-dir}} jolt-bin "--no-tier2" src-file)
            combined (str (:out t2-on) "\n" (:err t2-on))
            promoted (parse-stat combined "promote_compiled")
            entries  (parse-stat combined "entries")
            steps    (parse-stat combined "steps")
            kw-guards (parse-stat combined "katamari_kw_guards")]
        (println (format "  Tier 2 (threshold=1 --stats): out=%s (exit %d, %.1f ms)"
                         (str/trim (:out t2-on)) (:exit t2-on) (:ms t2-on)))
        (println (format "  Tier 2 stats: promote_compiled=%s entries=%s steps=%s katamari_kw_guards=%s"
                         promoted entries steps kw-guards))
        (println (format "  Tier 2 (--no-tier2):  out=%s (exit %d, %.1f ms)"
                         (str/trim (:out t2-off)) (:exit t2-off) (:ms t2-off)))
        (check! (zero? (:exit t2-on)) (str "Tier 2 run failed: " (:err t2-on)))
        (check! (zero? (:exit t2-off)) (str "No-Tier-2 run failed: " (:err t2-off)))
        (check! (= (str/trim (:out t2-on)) "[4100000 :rejected]")
                (str "Unexpected Tier 2 output: " (str/trim (:out t2-on))))
        (check! (= (str/trim (:out t2-on)) (str/trim (:out t2-off)))
                "Tier 2 vs --no-tier2 output mismatch")
        (check! (and promoted (>= promoted 1))
                (str "Expected promote_compiled >= 1, got " promoted " from:\n" (:err t2-on)))
        (check! (and entries (>= entries 1))
                (str "Expected entries >= 1, got " entries " from:\n" (:err t2-on)))
        (check! (and steps (>= steps 50000))
                (str "Expected steps >= 50000, got " steps " from:\n" (:err t2-on)))
        (check! (and kw-guards (>= kw-guards 1))
                (str "Expected katamari_kw_guards >= 1, got " kw-guards " from:\n" (:err t2-on))))
      (finally
        (fs/delete-tree tmp)))))

(defn -main []
  (run-jvm-interop-section)
  (run-shared-contracts-section)
  (run-light-cljs-matrix)
  (run-ir-visitor-matrix)
  (run-blood-jolt-tier2-section)
  (when (seq @failures)
    (binding [*out* *err*]
      (println (format "\nBENCHMARK VERIFICATION FAILED (%d checks)" (count @failures))))
    (System/exit 1))
  (println "\nALL BENCHMARK CHECKS PASSED"))

(-main)
