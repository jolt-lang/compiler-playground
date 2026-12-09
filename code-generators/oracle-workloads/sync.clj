#!/usr/bin/env jolt
(ns generated-project.sync
  (:require [babashka.fs :as fs]
            [clojure.data.json :as json]
            [clojure.string :as str]))

(def kit (fs/parent (fs/absolutize *file*)))
(load-file (str (fs/path kit "generate.clj")))
(alias 'gen 'generated-project.generate)

(def usage
  "Usage: jolt code-generators/oracle-workloads/sync.clj [--config FILE] [--list] [NAME ...]

Regenerate checked-in workloads declared in workloads.json (defaulting to all).
Existing target directories under outDir are replaced cleanly.")

(def allowed-keys
  #{:seed :lines :namespaceLines :only :exclude :portable
    :eventIndex :revisitPercent :collectionSizes})

(defn- csv-arg [v]
  (if (sequential? v) (str/join "," (map str v)) (str v)))

(defn spec->cli-args [name spec]
  (when-not (map? spec)
    (throw (ex-info (str "Workload '" name "' must be a JSON object") {:workload name})))
  (doseq [k (keys spec)]
    (when-not (allowed-keys k)
      (throw (ex-info (str "Unknown option " (clojure.core/name k) " in workload '" name "'")
                      {:workload name :option k}))))
  (cond-> []
    (contains? spec :seed) (into ["--seed" (str (:seed spec))])
    (contains? spec :lines) (into ["--lines" (str (:lines spec))])
    (contains? spec :namespaceLines) (into ["--namespace-lines" (str (:namespaceLines spec))])
    (contains? spec :only) (into ["--only" (csv-arg (:only spec))])
    (contains? spec :exclude) (into ["--exclude" (csv-arg (:exclude spec))])
    (:portable spec) (conj "--portable")
    (contains? spec :eventIndex) (into ["--event-index" (str (:eventIndex spec))])
    (contains? spec :revisitPercent) (into ["--revisit-percent" (str (:revisitPercent spec))])
    (contains? spec :collectionSizes) (into ["--collection-sizes" (csv-arg (:collectionSizes spec))])))

(defn parse-args [args]
  (loop [[arg & more] args
         opts {:config (str (fs/path kit "workloads.json")) :names []}]
    (cond
      (nil? arg) opts
      (or (= arg "--help") (= arg "-h")) (assoc opts :help true)
      (= arg "--list") (recur more (assoc opts :list true))
      (= arg "--config")
      (if (seq (first more))
        (recur (rest more) (assoc opts :config (first more)))
        (throw (ex-info "--config requires a file path" {})))
      (str/starts-with? arg "-")
      (throw (ex-info (str "Unknown option: " arg) {}))
      :else (recur more (update opts :names conj arg)))))

(defn safe-target [out-dir name]
  (when (or (str/blank? name) (str/includes? name "/") (str/includes? name "\\") (#{"." ".."} name))
    (throw (ex-info (str "Invalid workload folder name: " (pr-str name)) {:name name})))
  (let [base (fs/normalize (fs/absolutize out-dir))
        target (fs/normalize (fs/path base name))]
    (when-not (= base (fs/parent target))
      (throw (ex-info (str "Workload target escapes outDir: " name) {:target (str target)})))
    target))

(defn main [args]
  (try
    (let [{:keys [help list config names]} (parse-args args)]
      (if help
        (println usage)
        (let [cfg-path (fs/absolutize config)
              cfg-dir (fs/parent cfg-path)
              raw (json/read-str (slurp (str cfg-path)))
              out-dir-rel (get raw "outDir" "out")
              out-dir (fs/normalize (fs/path cfg-dir out-dir-rel))
              workloads (get raw "workloads")]
          (when-not (map? workloads)
            (throw (ex-info "Config must contain a \"workloads\" object" {:config (str cfg-path)})))
          (let [all-names (vec (sort (keys workloads)))
                selected (if (seq names) (vec (distinct names)) all-names)]
            (doseq [n selected]
              (when-not (contains? workloads n)
                (throw (ex-info (str "Unknown workload '" n "' (available: " (str/join ", " all-names) ")")
                                {:workload n :available all-names}))))
            (if list
              (doseq [n all-names] (println n))
              (doseq [n selected]
                (let [raw-spec (get workloads n)
                      spec (into {} (map (fn [[k v]] [(keyword k) v])) raw-spec)
                      target (safe-target out-dir n)
                      cli-args (spec->cli-args n spec)]
                  (println (str "==> " n " (" (str/join " " cli-args) ")"))
                  (when (fs/exists? target)
                    (fs/delete-tree target))
                  (gen/main (into [(str target)] cli-args)))))))))
    (catch Exception e
      (binding [*out* *err*] (println (str "sync: " (ex-message e))))
      (System/exit 1))))

(when (= (fs/absolutize *file*)
         (some-> (or (System/getProperty "jolt.file")
                     (System/getProperty "babashka.file"))
                 fs/absolutize))
  (main *command-line-args*))
