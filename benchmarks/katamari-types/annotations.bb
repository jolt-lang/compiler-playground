#!/usr/bin/env bb
(ns katamari-types.annotations
  "Measure whole-program acceptance independently of the timed profile sweeps."
  (:require [babashka.cli :as cli]
            [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(def root (-> *file* fs/absolutize fs/parent fs/parent fs/parent))
(def spec
  {:backend {:default "both" :desc "both, blood or light"}
   :lines {:default "5k" :coerce :string :desc "Source lines per project"}
   :seeds {:default "1,7,42" :coerce :string :desc "Comma-separated generation seeds"}
   :codes {:default "A0,A1,A2,A3" :desc "Comma-separated hunt codes with an A level"}
   :annotation-return {:default "infer" :desc "infer or int"}
   :isolate {:coerce :boolean :desc "Also build once per signature with the other signatures removed"}
   :blood {:default (str (fs/path root "target/blood-jolt/jolt")) :desc "Blood Jolt executable"}
   :light {:default (str (fs/path root "light-cljs/target/light-cljs")) :desc "light-cljs executable"}
   :out {:coerce :string :desc "Write the summary and per-project results as EDN"}
   :help {:coerce :boolean :desc "Print usage"}})

(defn- csv [value]
  (let [fields (mapv str/trim (str/split value #"," -1))]
    (when (some str/blank? fields)
      (throw (ex-info "Expected a nonempty comma-separated list" {:value value})))
    fields))

(defn- rejection [backend {:keys [exit err out]}]
  ;; A compiler crash, runtime exception or unrelated build error is a
  ;; failing test, never a measurement of how much the checker can prove.
  (when (and (= 1 exit) (not (str/includes? out "workload-ready"))
             (not (re-find #"blood trap:|panic:|internal compiler error" err)))
    (let [lines (str/split-lines err)
          pattern (case backend
                    :light #"^ERROR \[KatamariDiagKind\.(CheckFailed|ContractMismatch)\]: "
                    :blood #"\.clj:\d+:\d+: (invalid operand for |wrong arity for callback|contract violation in )")
          errors (filter #(re-find pattern %) lines)]
      (when (and (seq errors)
                 (not-any? #(and (or (str/starts-with? % "ERROR")
                                     (and (= backend :blood) (re-find #"\.clj:\d+:\d+: " %)))
                                 (not (re-find pattern %))) lines))
        {:status :rejected :diagnostics (count errors) :first-error (first errors)}))))

(defn- check-program [backend bin dir expected]
  (let [cmd (fn [& args] (apply p/sh {:dir (str dir)} args))
        build (case backend
                :light (cmd bin "release" "bench" "--no-cache" "--jobs" "1")
                :blood (p/sh {:dir (str dir) :in "run\n" :extra-env {"JOLT_AOT_CACHE" "0"}}
                             bin "run" "measure.clj" "42" "3"))]
    (if (zero? (:exit build))
      (let [actual (case backend
                     :light (str/trim (:out (p/check (cmd "node" "run-light.mjs" "42" "3"))))
                     :blood (second (re-matches #"workload-ready\s+\[(\d+) \d+\]\s*" (:out build))))]
        (when-not (and (re-matches #"\d+" expected) (= expected actual))
          (throw (ex-info "Oracle mismatch" {:expected expected :actual actual})))
        {:status :accepted :checksum (parse-long expected)})
      (or (rejection backend build)
          (throw (ex-info "Unexpected compiler failure" (select-keys build [:exit :err :out])))))))

(defn- require-control! [result]
  (when-not (= :accepted (:status result))
    (throw (ex-info "Unannotated control failed" result))))

(defn- isolate [dir manifest check]
  ;; Keep the same project and imports. Change only the signature maps, in
  ;; this probe's temporary directory, with both compiler caches disabled.
  (let [sig #"(?m)^(\(defn-? (\S+)) \{::kt/sig \[:-> [^\]]+\]\}"
        select (fn [src keep-name]
                 (str/replace src sig (fn [[full decl nm]] (if (= nm keep-name) full decl))))
        files (vec (for [{:keys [ns path]} (:files manifest)
                         :let [file (fs/file dir path)
                               src (slurp file)
                               names (mapv #(nth % 2) (re-seq sig src))]
                         :when (seq names)]
                     {:ns ns :file file :src src :names names :base (select src nil)}))]
    (when-not (= (get-in manifest [:annotations :signed]) (reduce + (map #(count (:names %)) files)))
      (throw (ex-info "Could not isolate every generated signature" {})))
    (doseq [{:keys [file base]} files] (spit file base))
    (require-control! (check))
    (vec (for [{:keys [ns file src base names]} files nm names]
           (do (spit file (select src nm))
               (let [result (check)]
                 (spit file base)
                 (assoc result :site [ns nm])))))))

(defn- probe [options backend seed code]
  (fs/with-temp-dir [dir {:prefix "katamari-annotations-"}]
    (let [kit (case backend :blood "code-generators" :light "light-cljs/benchmarks")
          generator (str (fs/path root kit "generated-project/generate.bb"))
          bin (str (fs/absolutize (get options backend)))
          _ (p/check (p/sh "bb" generator (str dir) "--seed" seed "--lines" (:lines options)
                           "--code" code "--annotation-mode" "probe"
                           "--annotation-return" (:annotation-return options)))
          m (edn/read-string (slurp (fs/file dir "manifest.edn")))
          {:keys [signed eligible]} (:annotations m)
          expected (str/trim (:out (p/check (p/sh {:dir (str dir)} "bb" "oracle.bb" "42" "3"))))
          check #(check-program backend bin dir expected)
          result (check)]
      (when (zero? signed) (require-control! result))
      (printf "%-5s %s seed=%s  %d/%d signed  %s\n" (name backend) code seed
              signed eligible (or (:first-error result) (str "accepted, checksum " (:checksum result))))
      (flush)
      (cond-> (assoc result :backend backend :code code :seed (parse-long seed) :annotations (:annotations m))
        (and (:isolate options) (pos? signed)) (assoc :isolated (isolate dir m check))))))

(defn- accepted [rows]
  (count (filter #(= :accepted (:status %)) rows)))

(defn -main [args]
  (let [{:keys [backend seeds codes out help] :as options} (cli/parse-opts args {:spec spec :restrict true})]
    (if help
      (println "Usage: bb benchmarks/katamari-types/annotations.bb [OPTIONS]\n" (cli/format-opts {:spec spec}))
      (let [backends (case backend "both" [:blood :light] "blood" [:blood] "light" [:light]
                           (throw (ex-info "--backend must be both, blood or light" {})))
            rows (vec (for [b backends code (csv codes) seed (csv seeds)] (probe options b seed code)))
            totals (for [[[b code] group] (sort-by key (group-by (juxt :backend :code) rows))
                         :let [sites (mapcat :isolated group)]]
                     (cond-> {:backend b :code code :accepted (accepted group) :projects (count group)}
                       (seq sites) (assoc :accepted-sites (accepted sites) :sites (count sites))))]
        (println "\nWhole programs accepted and verified")
        (doseq [{:keys [backend code accepted projects accepted-sites sites]} totals]
          (printf "%-5s %-12s %d/%d%s\n" (name backend) code accepted projects
                  (if sites (format "    individual signatures %d/%d" accepted-sites sites) "")))
        (when out
          (spit out (pr-str {:lines (:lines options) :return (:annotation-return options)
                             :totals (vec totals) :results rows})))))))

(when (= *file* (System/getProperty "babashka.file"))
  (-main *command-line-args*))
