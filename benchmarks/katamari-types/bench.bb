#!/usr/bin/env bb
;; Reproducible differential probe & benchmark harness for Issue #51.
;; Usage: bb benchmarks/katamari-types/bench.bb

(require '[babashka.fs :as fs]
         '[cheshire.core :as json]
         '[babashka.process :as p]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str])

(def repo-root (-> *file* fs/file fs/canonicalize fs/parent fs/parent fs/parent str))
(def jolt-bin (str (fs/path repo-root "target/blood-jolt/jolt")))
(def lcljs-bin (str (fs/path repo-root "light-cljs/target/light-cljs")))
(def probe-file (str (fs/path repo-root "benchmarks/katamari-types/jvm_interop_probe.clj")))
(def ir-ok-file (str (fs/path repo-root "benchmarks/katamari-types/jolt_ir_visitor.cljc")))
(def ir-bad-file (str (fs/path repo-root "benchmarks/katamari-types/jolt_ir_visitor_broken.cljc")))
(def contracts-file (str (fs/path repo-root "benchmarks/katamari-types/contracts_shared.cljc")))
(def jolt-core (fs/path repo-root "jolt/jolt-core/jolt"))

;; Use the compiler's validator and both fixture constructors as an independent
;; oracle. Loading the fixtures also runs their small example expressions.
(load-file (str (fs/path jolt-core "ir.clj")))
(binding [*out* (java.io.StringWriter.)]
  (load-file ir-ok-file)
  (load-file ir-bad-file))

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

(defn byte-count [s]
  (alength (.getBytes ^String s "UTF-8")))

(defn count-matches [s pat]
  (count (re-seq pat (or s ""))))

(defn count-call-sites [js name]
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

;; Compare the call for each named function, including the JVM return type.
;; Blood Jolt records the selected parameter descriptor in the dispatch key.
(def member-probes
  {"remove-value"   ["java/util/ArrayList.remove:(Ljava/lang/Object;)Z" "java.util.ArrayList.remove(Ljava/lang/Object;)"]
   "remove-index"   ["java/util/ArrayList.remove:(I)Ljava/lang/Object;" "java.util.ArrayList.remove(I)"]
   "append-object"  ["java/lang/StringBuilder.append:(Ljava/lang/Object;)Ljava/lang/StringBuilder;" "java.lang.StringBuilder.append(Ljava/lang/Object;)"]
   "append-chars"   ["java/lang/StringBuilder.append:([C)Ljava/lang/StringBuilder;" "java.lang.StringBuilder.append([C)"]
   "as-string"      ["java/lang/String.valueOf:(Ljava/lang/Object;)Ljava/lang/String;" "java.lang.String/valueOf(Ljava/lang/Object;)"]
   "as-chars"       ["java/lang/String.valueOf:([C)Ljava/lang/String;" "java.lang.String/valueOf([C)"]
   "encode-name"    ["java/lang/String.getBytes:(Ljava/lang/String;)[B" "java.lang.String.getBytes(Ljava/lang/String;)"]
   "output-field"   ["Field java/lang/System.out:Ljava/io/PrintStream;" "getstatic java.lang.System/out"]
   "builder"        ["java/lang/StringBuilder.\"<init>\":(Ljava/lang/String;)V" "java.lang.StringBuilder.<init>(Ljava/lang/String;)"]
   "builder-length" ["java/lang/StringBuilder.length:()I" "java.lang.StringBuilder.length()"]})

(defn check-member-selection []
  (fs/with-temp-dir [classes {:prefix "kt-bytecode-"}]
    (let [compile-form (str "(binding [*compile-path* " (pr-str (str classes))
                            " *compile-files* true] (load-file " (pr-str probe-file) "))")
          jvm (sh-ms "clojure" "-M" "-e" compile-form)
          class-name #(str "jvm_interop_probe$" (str/replace % "-" "_"))
          class-files (map #(str (fs/path classes (str (class-name %) ".class")))
                           (conj (keys member-probes) "encode"))
          bytecode (apply sh-ms "javap" "-c" class-files)
          explain (sh-ms jolt-bin "explain" probe-file)
          by-class (str/split (:out bytecode) #"(?m)^public final class ")
          reports (str/split (:out explain) #"(?m)^=== ")
          report (fn [name] (or (some #(when (str/starts-with? % (str name " ===")) %) reports) ""))
          code (fn [name] (or (some #(when (str/starts-with? % (str (class-name name) " ")) %) by-class) ""))]
      (doseq [run [jvm bytecode explain]] (check! (zero? (:exit run)) (:err run)))
      (doseq [[name [jvm-member jolt-member]] member-probes]
        (check! (str/includes? (code name) jvm-member) (str "Unexpected javap descriptor for " name))
        (check! (str/includes? (report name) (str "direct-jvm: " jolt-member))
                (str "Unexpected Blood Jolt descriptor for " name)))
      (check! (and (str/includes? (code "encode") "clojure/lang/Reflector.invokeInstanceMethod")
                   (str/includes? (report "encode") "reflective-jvm: .getBytes"))
              "Unhinted String.getBytes must retain reflective selection")
      (check! (str/includes? (report "remove-value") "mixed boxed Integer and Long")
              "Missing integer representation warning for object removal")
      (println "  Compared" (count member-probes) "direct members and one reflective call with javap"))))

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
    (println (format "  Blood Jolt stdout: %s (exit %d, %.1f ms, reflection warnings: %d, peak RSS: %.1f MiB)"
                     (str/trim (:out bj)) (:exit bj) (:ms bj) bj-warns (double (or bj-probe-rss 0.0))))
    (println (format "  Blood Jolt explain peak RSS: %.1f MiB" (double (or bj-exp-rss 0.0))))
    (println (format "  Stdout parity:     %s" (= (str/trim (:out jvm)) (str/trim (:out bj)))))
    (println (format "  Ambiguous (byte 97): JVM exit=%d (%s) | Blood Jolt exit=%d (%s)"
                     (:exit jvm-amb)
                     (str/trim (str/replace (:err jvm-amb) #"\s+" " "))
                     (:exit bj-amb)
                     (str/trim (str/replace (:err bj-amb) #"\s+" " "))))
    (println (format "  Warm JBC1 cache:   files=%d mtime_unchanged=%s cold=%.1f ms (RSS %.1f MiB) warm_med=%.1f ms cold_exit=%d warm_exit=%d cold_warns=%d warm_warns=%d"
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
    (let [locations #(mapv second (re-seq #"(?m)^Reflection warning, .*?:(\d+:\d+) -" (:err %)))]
      (check! (and (= 3 (count (locations jvm)))
                   (= (locations jvm) (locations bj) (locations cold-res) (locations warm-res)))
              "Reflection warning source locations differ between the JVM and cold/warm Jolt"))
    (doseq [[label result] [["JVM" jvm-amb] ["Blood Jolt" bj-amb]]]
      (check! (and (not (zero? (:exit result)))
                   (str/includes? (:err result) "More than one matching method found: append"))
              (str label " did not report the ambiguous byte overload: " result)))
    (check! (zero? (:exit cold-res)) (str "Cold cache require failed: " (:err cold-res)))
    (doseq [result warm-runs]
      (check! (and (zero? (:exit result))
                   (= (:out result) (:out cold-res) (:out jvm))
                   (= 3 (count-matches (:err result) #"Reflection warning")))
              (str "Warm cache output or warnings changed: " result)))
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
  (let [callee (jolt.ir/local 'f)
        args [(jolt.ir/const 1)]
        ok-node (katamari-bench.jolt-ir-visitor/make-invoke callee args)
        bad-node (katamari-bench.jolt-ir-visitor-broken/make-invoke callee args)
        bj-c (sh-ms jolt-bin contracts-file)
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
    (check! (= (str/trim (:out bj-c)) "[\"0.1.0\" true false false false :rejected :rejected [\"A\" \"B\"] \"A\"]")
            (str "Unexpected Blood Jolt contracts_shared output: " (str/trim (:out bj-c))))
    (check! (cli-parity? (:out bj-c) (:out lc-c)) "contracts_shared parity mismatch")
    (check! (and (contains? ok-node :extra-meta) (empty? (jolt.ir/node-problems ok-node)))
            "Jolt IR should accept the extra metadata on the invoke node")
    (check! (some #(str/includes? % ":args") (jolt.ir/node-problems bad-node))
            "Jolt IR did not detect the missing :args field")
    (doseq [[label bin res txt] [["Blood Jolt" jolt-bin bj-exp bj-exp-txt]
                                ["light-cljs" lcljs-bin lc-exp lc-exp-txt]]]
      (let [ex (sh-ms bin "explain" contracts-file)]
        (check! (and (zero? (:exit ex)) (str/includes? (:out ex) "vector<string min=1>"))
                (str label " did not infer a nonempty string vector for skus")))
      (check! (and (zero? (:exit res))
                   (re-find #"producer: .*make-invoke" txt)
                   (re-find #"consumer: .*count-invoke-args" txt)
                   (str/includes? txt ":args")
                   (str/includes? txt ":argv"))
              (str label " did not pair the missing :args lookup with its :argv producer")))
    (check! (zero? (:exit bj-ir)) (str "Blood Jolt jolt_ir_visitor failed: " (:err bj-ir)))
    (check! (zero? (:exit lc-ir)) (str "light-cljs jolt_ir_visitor failed: " (:err lc-ir)))
    (check! (= (str/trim (:out bj-ir)) "[2 1]")
            (str "Unexpected Blood Jolt jolt_ir_visitor output: " (str/trim (:out bj-ir))))
    (check! (cli-parity? (:out bj-ir) (:out lc-ir)) "jolt_ir_visitor parity mismatch")))

(def event-src
  "(defn event [x]
     (if (string? x)
       {:kind :label :value x}
       {:kind :sample :value (bit-and (long x) 1023)}))")

(def direct-src
  (str "(ns demo.direct)\n" event-src "
(defn classify [x]
  (let [e (event x)]
    (case (:kind e)
      :label (count (:value e))
      :sample (inc (:value e)))))
(js/console.log (pr-str (mapv classify [42 \"one\" \"xy\" -1 \"\"])))"))

(def producer-src
  (str event-src "\n(def events (mapv event [42 \"one\" \"xy\" -1 \"\"]))"))

(def consumer-src
  "(defn label? [e] (= :label (:kind e)))
(defn label-lengths [xs]
  (->> xs (filterv label?) (mapv (fn [e] (count (:value e))))))
(defn start [events]
  [(label-lengths events)
   (label-lengths [{:kind :label :value [1 2]}])
   (mapv :kind events)])")

(defn run-boundaries []
  (println "\n=== Direct case, warm invalidation and an escaping vector ===")
  (let [expected "[[3 2 0] [2] [:sample :label :label :sample :label]]"
        session (sh-ms lcljs-bin "-e" producer-src "-e" (str consumer-src "\n(start events)"))]
    (check! (and (zero? (:exit session)) (= expected (str/trim (:out session))))
            (str "Separate producer and consumer evaluations failed: " session))
    (fs/with-temp-dir [tmp {:prefix "kt-boundaries-"}]
      (let [src (str (fs/create-dirs (fs/path tmp "src" "demo")))
            file (fs/file src "direct.cljs")
            driver (str (fs/path repo-root "light-cljs/tests/support/chunked_execution.mjs"))
            build (fn [variant entry & flags]
                    (apply sh-ms lcljs-bin "release" "--entry" entry
                           "--source-paths" (str (fs/parent src)) "--pseudo-names"
                           "--cache-dir" (str (fs/path tmp (str variant "-cache")))
                           (concat (when (= variant "stock") ["--no-katamari-opt"]) flags)))]
        (spit (fs/file src "producer.cljs")
              (str "(ns demo.producer (:require [light.lazy :as lazy]))\n" producer-src "
(def consume (lazy/loadable demo.consumer/start))
(.then (lazy/load consume) (fn [f] (js/console.log (pr-str (f events)))))"))
        (spit (fs/file src "consumer.cljs") (str "(ns demo.consumer)\n" consumer-src))
        (doseq [variant ["stock" "opt"]]
          (let [out (str (fs/path tmp variant))
                compiled (build variant "demo.producer" "--out-dir" out)]
            (check! (zero? (:exit compiled)) (str variant " split build failed: " (:err compiled)))
            (when (zero? (:exit compiled))
              (let [js (slurp (fs/file out "demo.consumer.js"))
                    run (sh-ms "node" driver out "demo.producer.js")
                    actual (when (zero? (:exit run)) (:stdout (json/parse-string (:out run) true)))]
                (check! (= (str expected "\n") actual) (str variant " escaping vector mismatch: " run))
                (check! (= 1 (count-call-sites js "countSite")) "Unknown payload must retain generic count")
                (check! (zero? (count-call-sites js "bufToVector")) "Escaping vector cannot be reused")
                (println " " variant "split consumer" (str/trim (or actual "")) "generic count retained")))))
        ;; The changed producer reuses the optimized build's cache.
        (doseq [[variant source output sites]
                [["stock" direct-src "[43 3 2 1024 0]" 1]
                 ["opt" direct-src "[43 3 2 1024 0]" 0]
                 ["opt" (str/replace direct-src ":label :value x" ":label :value [1 2]")
                  "[43 2 2 1024 2]" 1]]]
          (spit file source)
          (let [compiled (build variant "demo.direct")
                js (:out compiled)
                run (sh-ms {:in js} "node" "-")
                count-sites (count-call-sites js "countSite")]
            (check! (and (zero? (:exit compiled)) (str/blank? (:err compiled)))
                    (str "Direct case compile failed: " (:err compiled)))
            (check! (and (zero? (:exit run)) (= output (str/trim (:out run))) (= sites count-sites))
                    (str "Wrong direct case result or lowering: " output " " run))
            (println " " variant "direct case" (str/trim (:out run)) "count sites" count-sites)))))))

(defn check-cached-leaf-edits []
  (let [event "(defn event [x] {:x x :extra 567890})"
        project "(defn project [m] (:x m))"]
    ;; Editing just the final namespace must preserve both protocol
    ;; extensions and the agreement on storage across a callback boundary.
    (doseq [[label prefix leaf expected]
            [["ILookup" "(extend-type PersistentArrayMap ILookup (-lookup ([_ k] 999) ([_ k nf] 999)))"
              "(defn main [x] (let [m {:x x :unused %d}] (:x m)))" "999"]
             ["producer" event
              (str project "\n(defn main [m] (pr-str [(:x m) (mapv project (mapv lib/event [1 %d]))]))")
              "[nil [1 %d]]"]
             ["consumer" project
              (str event "\n(defn main [m] (pr-str [{:x m :extra 567890} (mapv lib/project (mapv event [1 %d]))]))")
              "[{:x 3, :extra 567890} [1 %d]]"]]]
      (fs/with-temp-dir [tmp {:prefix "kt-leaf-"}]
        (let [src (fs/create-dirs (fs/path tmp "src" "demo"))
              opts {:dir tmp}]
          (spit (fs/file tmp "package.json") "{\"type\":\"module\"}")
          ;; Keep enough forms in the prefix for incremental leaf preparation.
          (spit (fs/file src "lib.cljs")
                (str "(ns demo.lib)\n" prefix "\n" (apply str (repeat 20 "(js/Math.sin 1)\n"))))
          (doseq [[build n] [[:cold 2] [:incremental 23] [:uncached 23]]]
            (spit (fs/file src "main.cljs")
                  (str "(ns demo.main (:require [demo.lib :as lib]))\n" (format leaf n) "\n"))
            (let [res (apply sh-ms opts lcljs-bin "release" "--entry" "demo.main"
                             "--export" "default=demo.main/main" "--source-paths" "src"
                             "--out-dir" "out" "--stats"
                             (if (= build :uncached) ["--no-cache"] ["--cache-dir" "cache"]))]
              (check! (zero? (:exit res)) (str label " " build " compilation failed " (:err res)))
              (when (= build :incremental)
                (check! (re-find #"(?m)^cache\.hits [1-9]" (:err res)) (str "Expected cached " label)))
              (when (zero? (:exit res))
                (let [run (sh-ms opts "node" "--input-type=module" "-e"
                                 "import main from './out/demo.main.js'; console.log(main(3))")]
                  (check! (and (zero? (:exit run)) (= (format expected n) (str/trim (:out run))))
                          (str label " " build " expected " (format expected n)
                               ", got " (:out run) (:err run))))))))))))

(defn run-js [mode js]
  (let [file (str (fs/path repo-root "benchmarks/katamari-types/measure.mjs"))
        run (sh-ms {:in js} "node" "--expose-gc" file mode)]
    (when-not (zero? (:exit run))
      (throw (ex-info (str "Node " mode " failed") {:error (:err run)})))
    (json/parse-string (:out run) true)))

;; Same advanced compiler for every variant, with a fresh process per trial.
(defn compile-sample [file & flags]
  (let [args (into [lcljs-bin "debug" "compile" "--optimize" "advanced"] flags)
        compile! (fn [runner more]
                   (let [result (apply runner (conj (into args more) file))]
                     (when-not (zero? (:exit result))
                       (throw (ex-info (str "Compile failed for " file) {:error (:err result)})))
                     result))
        trials (repeatedly 5 #(compile! sh-ms []))
        js (:out (first trials))
        rss (:rss-mb (compile! sh-ms-rss []))]
    (check! (every? #(= js (:out %)) trials) (str "Unstable JS for " file " " flags))
    {:js js :pseudo (:out (compile! sh-ms ["--pseudo-names"]))
     :compile-ms (median (map :ms trials)) :rss rss}))

(defn run-samples [mode samples]
  ;; Rotate the starting program, giving each variant every position once.
  (let [n (count samples)
        runs (for [i (range n)
                   [label sample] (take n (drop i (cycle samples)))]
               (assoc (run-js mode (:js sample)) :label label))
        by-label (group-by :label runs)]
    (doseq [[label {:keys [js compile-ms rss]}] samples]
      (let [results (by-label label)]
        (println (format "  %-15s compile=%.1f ms RSS=%s js=%d bytes Node=%.3f ms heap=%.0f B/call"
                         label compile-ms (if rss (format "%.1f MiB" rss) "unavailable")
                         (byte-count js) (median (map :ms results))
                         (double (median (map :heapBytes results)))))))))

(def pipeline-src
  (str event-src "\n(defn label? [e] (= :label (:kind e)))
(defn label-lengths [xs]
  (->> xs (mapv event) (filterv label?) (mapv (fn [e] (count (:value e))))))
(let [sample-in [42 \"one\" \"xy\" -1 \"\"]
      bench-in [42 \"one\" \"xy\" -1 \"\" 7 \"hello\" 99 \"a\" \"bcde\" 0 \"\" 512 \"katamari\" 13 \"z\"
                42 \"one\" \"xy\" -1 \"\" 7 \"hello\" 99 \"a\" \"bcde\" 0 \"\" 512 \"katamari\" 13 \"z\"]]
  (set! js/__ktOut (pr-str (label-lengths sample-in)))
  (set! js/__ktBenchOut (pr-str (label-lengths bench-in)))
  (set! js/__ktBenchSum (fn [v] (reduce + 0 v)))
  (set! js/__ktBench (fn [] (label-lengths bench-in))))"))

(def dispatch-only-src
  (str/replace pipeline-src "(count (:value e))" "(.-length (:value e))"))

(def guarded-src
  (str/replace pipeline-src "(count (:value e))"
               "(let [v (:value e)] (if (string? v) (.-length v) (count v)))"))

;; Keep one string test per input and construct the same maps. Binding each
;; key separately loses the producer's correlation in the abstract domain.
(def per-key-union-src
  (str/replace
   pipeline-src event-src
   "(defn event [x]
      (let [label (string? x)
            k (if label :label :sample)
            v (if label x (bit-and (long x) 1023))]
        {:kind k :value v}))"))

(defn check-warm-release [tmp]
  (let [src (fs/create-dirs (fs/path tmp "src" "demo"))
        cache (str (fs/path tmp "cache"))
        _ (spit (fs/file src "pipe.cljs") (str "(ns demo.pipe)\n" pipeline-src))
        build #(sh-ms lcljs-bin "release" "--entry" "demo.pipe"
                      "--source-paths" (str (fs/parent src)) "--cache-dir" cache)
        cold (build)
        files (count (fs/glob cache "**"))
        runs (repeatedly 5 build)]
    (check! (zero? (:exit cold)) (str "Cold release failed: " (:err cold)))
    (check! (pos? files) "Release did not populate --cache-dir")
    (check! (every? #(and (zero? (:exit %)) (= (:out cold) (:out %))) runs)
            "Warm release failed or changed the output")
    (println (format "  light-cljs release cache_entries=%d cold=%.1f ms warm=%.1f ms"
                     files (:ms cold) (median (map :ms runs))))))

(defn run-light-cljs-matrix []
  (println "\n=== 3. light-cljs pipeline (32 elements, 2000 calls per batch) ===")
  (fs/with-temp-dir [tmp {:prefix "kt-lcljs-bench-"}]
    (let [compile-src (fn [file src & flags]
                        (let [path (str (fs/path tmp file))]
                          (spit path src)
                          (apply compile-sample path flags)))
          noinf (compile-src "pipe.cljs" pipeline-src "--no-katamari-infer")
          stock (compile-src "pipe.cljs" pipeline-src "--no-katamari-opt")
          disp (compile-src "dispatch.cljs" dispatch-only-src "--no-katamari-opt")
          union (compile-src "union.cljs" per-key-union-src)
          guarded (compile-src "guard.cljs" guarded-src)
          opt (compile-src "pipe.cljs" pipeline-src)]
      (check! (= (:js noinf) (:js stock)) "Inference with optimizations off changed pipeline JS")
      (doseq [[label {:keys [pseudo]} sites calls]
              [["stock" stock 1 [32 18 32 50 3 0 0 0]]
               ["dispatch-only" disp 0 [32 0 32 50 3 0 0 0]]
               ["per-key" union 1 [32 18 0 0 0 1 1 1]]
               ["guarded" guarded 1 [50 0 0 0 0 1 1 1]]
               ["opt" opt 0 [32 0 0 0 0 1 1 1]]]]
        (let [hits (run-js "counts" pseudo)
              actual (mapv hits [:isString :countSite :arrayMapOfLiteral :getSite
                                 :persistentBang :bufToVector :bufMapvInPlace :bufFiltervInPlace])
              count-sites (count-call-sites pseudo "countSite")]
          (check! (= sites count-sites) (str label " generic count sites " count-sites))
          (check! (= calls actual) (str label " runtime counts " hits))
          (println " " label "count sites" count-sites "calls" hits)))
      (run-samples "pipeline" [["no-infer" noinf] ["stock" stock] ["dispatch-only" disp]
                               ["per-key" union] ["guarded" guarded] ["opt" opt]])
      (check-warm-release tmp))))

(defn hints-visitor-source []
  ;; Read the two portable definitions directly. Loading the full hints
  ;; namespace would also load the Chez-specific host adapter.
  (with-open [r (java.io.PushbackReader. (io/reader (fs/file jolt-core "analyzer/hints.clj")))]
    (loop [forms []]
      (let [form (read {:eof nil} r)]
        (case (second form)
          jvm-boolean-inlines (recur (conj forms form))
          jvm-boolean-prim? (str/join "\n" (map pr-str (conj forms form)))
          (if form
            (recur forms)
            (throw (ex-info "Missing jvm-boolean-prim? in Jolt's hints analyzer" {}))))))))

(defn visitor-workload []
  (let [x (jolt.ir/local 'x)
        y (jolt.ir/const 1)
        eq (jolt.ir/var-ref 'clojure.core '=)
        nodes [y x (jolt.ir/invoke (jolt.ir/var-ref 'clojure.core 'nil?) [x])
               (jolt.ir/invoke eq [y])
               (assoc (jolt.ir/invoke eq [y y]) :extra-meta {:line 42})
               (jolt.ir/invoke (jolt.ir/var-ref 'user '=) [y y])]]
    (doseq [node nodes]
      (check! (empty? (jolt.ir/node-problems node)) (str "Invalid visitor input " node)))
    (str (hints-visitor-source)
         "\n(def nodes '" (pr-str nodes) ")\n"
         "(defn classify [xs]
            (mapv (fn [node] (boolean (jvm-boolean-prim? node {:jprims {'x :boolean}}))) xs))\n")))

(defn run-ir-visitor-matrix []
  (println "\n=== 4. Jolt analyzer jvm-boolean-prim? (24 nodes, 2000 calls per batch) ===")
  (fs/with-temp-dir [tmp {:prefix "kt-ir-bench-"}]
    (let [src-file (str (fs/path tmp "visitor.cljs"))
          base-src (visitor-workload)
          probe (str (fs/path tmp "visitor.cljc"))]
      (spit probe (str base-src "(prn (classify nodes))\n"))
      (doseq [bin [jolt-bin lcljs-bin]]
        (let [res (sh-ms bin probe)]
          (check! (and (zero? (:exit res))
                       (cli-parity? "[false true true false true false]" (:out res)))
                  (str bin " returned the wrong primitive classifications: " (:out res) (:err res)))))
      (spit src-file
            (str base-src
                 "(let [big-nodes (vec (apply concat (repeat 4 nodes)))]
                    (set! js/__ktOut (pr-str (classify nodes)))
                    (set! js/__ktBench (fn [] (count (filterv identity (classify big-nodes))))))"))
      (let [noinf (compile-sample src-file "--no-katamari-infer")
            stock (compile-sample src-file "--no-katamari-opt")
            opt (compile-sample src-file)]
        (check! (= (:js noinf) (:js stock)) "Inference with optimizations off changed visitor JS")
        (println "  Identical visitor JS for stock and opt" (= (:js stock) (:js opt)))
        (run-samples "visitor" [["no-infer" noinf] ["stock" stock] ["opt" opt]])))))

(defn run-entry-probe [projection]
  (println "  Reading" projection)
  (let [tmp (str (fs/create-temp-dir {:prefix "kt-t2-"}))
        cache-dir (str (fs/path tmp "jolt-cache"))
        src-file (str (fs/path tmp "t2.clj"))
        src (str "(ns kt.tier2.probe (:require [katamari.types :as t]))
(t/def Rec [:map [:probe/n :int]])
(defn sum-n {::t/sig [:-> Rec :int]} [r]
  (loop [i 0 acc 0]
    (if (< i 50000)
      (recur (inc i) (+ acc " projection "))
      acc)))
(let [r {:n 9 :other/n 11 :probe/n 41}
      s (+ (sum-n r) (sum-n r))
      bad (try (sum-n {:probe/n \"bad\"}) (catch Exception _ :rejected))]
  (prn [s bad]))")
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

(defn run-blood-jolt-tier2-section []
  (println "\n=== 5. Blood Jolt Tier 2 entry_kw_facts Probe ===")
  (doseq [projection ["(:probe/n r)" "(get r :probe/n)"]]
    (run-entry-probe projection)))

(defn run-map-loops []
  (println "\n=== 6. Blood Jolt private map loops (500,000 iterations) ===")
  (fs/with-temp-dir [dir {:prefix "kt-map-loops-"}]
    (fs/create-dirs (fs/path dir "src"))
    (spit (fs/file dir "deps.edn") "{:paths [\"src\"]}")
    (fs/copy (fs/path repo-root "benchmarks/katamari-types/map_loops.clj")
             (fs/path dir "src/map_loops.clj"))
    (let [opts {:dir (str dir) :extra-env {"JOLT_CACHE_DIR" (str (fs/path dir "cache"))}}
          compiled (sh-ms opts jolt-bin "compile" "--stats" "--dump-ir=hir,lir" "-m" "map-loops")
          plain (sh-ms opts jolt-bin "--no-tier2" "-m" "map-loops")]
      (doseq [[label run] [["no-tier2" plain] ["compiled" compiled]]]
        (check! (zero? (:exit run)) (str label " map loops failed " (:err run)))
        (let [rows (mapv edn/read-string (str/split-lines (:out run)))]
          (check! (= 12 (count rows)) (str label " incomplete loop samples"))
          (doseq [[i [n a b c]] (map-indexed vector rows)]
            (check! (= n (+ 500000 i)) (str label " unexpected input " n))
            (check! (= (* n n) a b c) (str label " loop results " [n a b c])))
          (when (= 12 (count rows))
            (let [ms (fn [col] (/ (median (map #(nth % col) (drop 5 rows))) 1e6))]
              (println (format "  %-10s two fields %.3f ms, tagged %.3f ms, scalar %.3f ms"
                               label (ms 4) (ms 5) (ms 6)))))))
      (let [ir (:err compiled)
            protos (set (map second (re-seq #"(?m)^lir fn proto=(\d+)" ir)))
            entries (some-> (re-find #"\bentries=(\d+) steps=" ir) second parse-long)]
        ;; The scalar control alone can produce a successful compilation.
        (check! (>= (count protos) 3) "Expected native code for all three loop bodies")
        (check! (>= (or entries 0) 36) "Expected all twelve calls of each loop to enter Tier 2")
        (check! (not (re-find #"\b(make_map|get_kw_ic|i64\.and)\b" ir))
                "Map construction, lookup or the unused bit mask survived in the loop IR")))))

(defn check-annotation-probe []
  (fs/with-temp-dir [tmp {:prefix "katamari-probe-test-"}]
    (let [report (str (fs/path tmp "sites.edn"))
          script (str (fs/path repo-root "benchmarks/katamari-types/annotations.bb"))]
      (p/check (p/sh "bb" script "--codes" "A0,A1,A3" "--seeds" "42" "--lines" "1k"
                     "--isolate" "--out" report))
      (let [rows (:results (edn/read-string (slurp report)))]
        (doseq [backend [:blood :light]
                :let [[control boundaries all] (filter #(= backend (:backend %)) rows)
                      sites (:isolated all)]]
          (check! (and (= :accepted (:status control) (:status boundaries))
                       (= (:checksum control) (:checksum boundaries)))
                  (str backend " boundary annotations changed the control"))
          (check! (and (seq sites)
                       (= (get-in all [:annotations :candidates]) (count sites) (count (set (map :site sites))))
                       (every? #(case (:status %)
                                  :accepted (= (:checksum %) (:checksum control))
                                  :rejected (seq (:first-error %))
                                  false) sites))
                  (str backend " missing or invalid individual signature results")))))))

(defn -main []
  (run-jvm-interop-section)
  (check-member-selection)
  (run-shared-contracts-section)
  (run-boundaries)
  (check-cached-leaf-edits)
  (run-light-cljs-matrix)
  (run-ir-visitor-matrix)
  (run-blood-jolt-tier2-section)
  (run-map-loops)
  (check-annotation-probe)
  (when (seq @failures)
    (binding [*out* *err*]
      (println (format "\nBENCHMARK VERIFICATION FAILED (%d checks)" (count @failures))))
    (System/exit 1))
  (println "\nALL BENCHMARK CHECKS PASSED"))

(-main)
