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

(defn sh-ms [& cmd]
  (let [[opts args] (if (map? (first cmd)) [(first cmd) (rest cmd)] [{} cmd])
        t0 (System/nanoTime)
        res (apply p/shell (merge {:out :string :err :string :continue true} opts) args)
        dt-ms (/ (double (- (System/nanoTime) t0)) 1e6)]
    (assoc res :ms dt-ms)))

(defn median [xs]
  (let [s (sort xs) n (count s)]
    (if (odd? n) (nth s (quot n 2))
        (/ (+ (nth s (dec (quot n 2))) (nth s (quot n 2))) 2.0))))

(defn count-matches [s pat]
  (count (re-seq pat (or s ""))))

(defn run-jvm-interop-section []
  (println "=== 1. JVM Interop Differential Probe ===")
  (let [jvm (sh-ms "clojure" "-M" probe-file)
        bj  (sh-ms jolt-bin probe-file)
        jvm-amb (sh-ms "clojure" "-M" "-e" "(str (.append (StringBuilder.) (byte 97)))")
        bj-amb  (sh-ms jolt-bin "-e" "(str (.append (StringBuilder.) (byte 97)))")
        jvm-warns (count-matches (:err jvm) #"Reflection warning")
        bj-warns  (count-matches (:err bj) #"Reflection warning")
        cache-dir (str (fs/create-temp-dir {:prefix "kt-cache-"}))
        cold-res (sh-ms {:extra-env {"JOLT_CACHE_DIR" cache-dir "JOLT_AOT_CACHE" "1"}} jolt-bin probe-file)
        warm-res (sh-ms {:extra-env {"JOLT_CACHE_DIR" cache-dir "JOLT_AOT_CACHE" "1"}} jolt-bin probe-file)
        _ (fs/delete-tree cache-dir)]
    (println (format "  JVM stdout:        %s (exit %d, %.1f ms, reflection warnings: %d)"
                     (str/trim (:out jvm)) (:exit jvm) (:ms jvm) jvm-warns))
    (println (format "  Blood Jolt stdout: %s (exit %d, %.1f ms, reflection warnings: %d)"
                     (str/trim (:out bj)) (:exit bj) (:ms bj) bj-warns))
    (println (format "  Stdout parity:     %s" (= (str/trim (:out jvm)) (str/trim (:out bj)))))
    (println (format "  Ambiguous (byte 97): JVM exit=%d (%s) | Blood Jolt exit=%d (%s)"
                     (:exit jvm-amb)
                     (str/trim (str/replace (:err jvm-amb) #"\s+" " "))
                     (:exit bj-amb)
                     (str/trim (str/replace (:err bj-amb) #"\s+" " "))))
    (println (format "  Warm JBC1 cache warnings: cold=%d warm=%d"
                     (count-matches (:err cold-res) #"Reflection warning")
                     (count-matches (:err warm-res) #"Reflection warning")))
    (println (format "  Blood Jolt startup (cold -e 1): %.1f ms"
                     (median (for [_ (range 5)] (:ms (sh-ms jolt-bin "-e" "1"))))))
    (println (format "  jvm_signatures.blood size: %d bytes"
                     (fs/size (fs/path repo-root "blood-jolt/src/comp/jvm_signatures.blood"))))))

(defn run-shared-contracts-section []
  (println "\n=== 2. Shared Contracts & Jolt IR Visitor ===")
  (let [bj-c (sh-ms jolt-bin contracts-file)
        lc-c (sh-ms lcljs-bin contracts-file)
        bj-ir (sh-ms jolt-bin ir-ok-file)
        lc-ir (sh-ms lcljs-bin ir-ok-file)
        bj-exp (sh-ms jolt-bin "explain" ir-bad-file)
        lc-exp (sh-ms lcljs-bin "explain" ir-bad-file)]
    (println (format "  contracts_shared.cljc: Blood Jolt=%s (exit %d) | light-cljs=%s (exit %d)"
                     (str/trim (:out bj-c)) (:exit bj-c) (str/trim (:out lc-c)) (:exit lc-c)))
    (println (format "  jolt_ir_visitor.cljc:  Blood Jolt=%s (exit %d) | light-cljs=%s (exit %d)"
                     (str/trim (:out bj-ir)) (:exit bj-ir) (str/trim (:out lc-ir)) (:exit lc-ir)))
    (println (format "  broken :argv explain:  Blood Jolt exit=%d mentions :args=%s | light-cljs exit=%d mentions :args=%s"
                     (:exit bj-exp) (str/includes? (str (:out bj-exp) (:err bj-exp)) ":args")
                     (:exit lc-exp) (str/includes? (str (:out lc-exp) (:err lc-exp)) ":args")))))

(def pipeline-src
  "(defn event [x]
  (if (string? x)
    {:kind :label :value x}
    {:kind :sample :value (bit-and (long x) 1023)}))
(defn label? [e] (= :label (:kind e)))
(defn label-lengths [xs]
  (->> xs (mapv event) (filterv label?) (mapv (fn [e] (count (:value e))))))
(label-lengths [42 \"one\" \"xy\" -1 \"\"])")

(defn run-light-cljs-matrix []
  (println "\n=== 3. light-cljs Pipeline Comparison Matrix ===")
  (let [tmp (str (fs/create-temp-dir {:prefix "kt-lcljs-bench-"}))
        src-file (str (fs/path tmp "pipe.cljs"))
        stock-js (str (fs/path tmp "stock.js"))
        opt-js   (str (fs/path tmp "opt.js"))
        driver-js (str (fs/path tmp "driver.mjs"))]
    (try
      (spit src-file pipeline-src)
      (let [stock-c (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" "--no-katamari-opt" src-file)
            opt-c   (sh-ms lcljs-bin "debug" "compile" "--optimize" "advanced" src-file)
            stock-txt (if (zero? (:exit stock-c)) (:out stock-c) "")
            opt-txt   (if (zero? (:exit opt-c)) (:out opt-c) "")]
        (when (zero? (:exit stock-c)) (spit stock-js stock-txt))
        (when (zero? (:exit opt-c)) (spit opt-js opt-txt))
        (println (format "  stock (--no-katamari-opt): exit=%d compile=%.1f ms js=%d bytes countSite=%d bufToVector=%d .length=%d"
                         (:exit stock-c) (:ms stock-c) (count stock-txt)
                         (count-matches stock-txt #"countSite")
                         (count-matches stock-txt #"bufToVector")
                         (count-matches stock-txt #"\.length")))
        (println (format "  katamari opt:              exit=%d compile=%.1f ms js=%d bytes countSite=%d bufToVector=%d .length=%d"
                         (:exit opt-c) (:ms opt-c) (count opt-txt)
                         (count-matches opt-txt #"countSite")
                         (count-matches opt-txt #"bufToVector")
                         (count-matches opt-txt #"\.length")))
        (when (and (zero? (:exit stock-c)) (zero? (:exit opt-c)))
          (spit driver-js
                "import fs from 'node:fs';
import { performance } from 'node:perf_hooks';
const jsPath = process.argv[2];
const code = fs.readFileSync(jsPath, 'utf8');
const fn = new Function(code);
const times = [];
let sink = 0;
for (let w = 0; w < 4; w++) sink += String(fn()).length;
for (let r = 0; r < 7; r++) {
  const t0 = performance.now();
  for (let it = 0; it < 200; it++) sink += String(fn()).length;
  times.push(performance.now() - t0);
}
times.sort((a, b) => a - b);
console.log(JSON.stringify({ median_ms: Number(times[Math.floor(times.length / 2)].toFixed(3)), sink }));")
          (let [s-run (sh-ms "node" driver-js stock-js)
                o-run (sh-ms "node" driver-js opt-js)]
            (println (format "  Node script (200x): stock=%s | opt=%s"
                             (str/trim (:out s-run)) (str/trim (:out o-run)))))))
      (finally
        (fs/delete-tree tmp)))))

(defn -main []
  (run-jvm-interop-section)
  (run-shared-contracts-section)
  (run-light-cljs-matrix))

(-main)
