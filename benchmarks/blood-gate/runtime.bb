(ns blood-gate.runtime
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str]))

(alias 'policy 'blood-gate.policy)

(def root (-> *file* fs/absolutize fs/parent fs/parent fs/parent))
(def source "blood-jolt")
(def candidate-packages [source "katamari/prims" "katamari/syntax" "katamari/types"])
(def candidate-sources
  (into ["package.lock" (str source "/native")]
        (for [pkg candidate-packages file ["package.blood" "src"]] (str pkg "/" file))))
(def candidate-inputs (into ["workspace.blood"] candidate-sources))
(def flags ["build" "jolt.cli.main" "--opt" "3" "--lto" "thin"])

(defn command!
  "Bound subprocesses, including the microbenchmarks. Time to process exit
  is used only by the one-shot CLI group."
  [dir cmd & [env]]
  (let [opts {:cmd cmd :dir (str dir) :extra-env env :out :string :err :string
              :shutdown process/destroy-tree}
        start (System/nanoTime)
        p (process/process opts)
        result (deref p 600000 nil)
        elapsed (- (System/nanoTime) start)]
    (when-not result (process/destroy-tree p))
    (when-not (and result (zero? (:exit result)))
      (let [message (str (:err result) "\n" (:out result))]
        (throw (ex-info (str (first cmd) (if result " failed" " timed out"))
                        {:exit (:exit result) :command (take 2 cmd)
                         :diagnostic (subs message 0 (min 1200 (count message)))}))))
    (assoc result :ns elapsed)))

(defn output [dir & cmd] (str/trim (:out (command! dir (vec cmd)))))

(defn sha256 [path]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (apply str (map #(format "%02x" %) (.digest digest (fs/read-all-bytes path))))))

(defn verify-pin! [{:keys [baseline tree]}]
  (policy/ensure! (every? #(and (string? %) (re-matches #"[0-9a-f]{40}" %)) [baseline tree])
                  "Pin the full baseline commit and tree IDs" {:baseline baseline :tree tree})
  (let [git (fn [spec]
              (try
                (output root "git" "rev-parse" "--verify" spec)
                (catch Exception e
                  (throw (ex-info "Cannot read the pinned Blood commit. Check the checkout history."
                                  {:baseline baseline :cause (ex-data e)} e)))))]
    (policy/ensure! (and (= baseline (git (str baseline "^{commit}")))
                         (= tree (git (str baseline "^{tree}"))))
                    "Baseline tree does not match the pinned commit" {:baseline baseline :tree tree})))

(defn stage-candidate! [candidate]
  ;; Keep local path dependencies intact without bringing the JS compiler,
  ;; its native links or the developer's store into the measured build.
  (let [workspace (slurp (fs/file root "workspace.blood"))
        [_ pin] (re-find #"(?m)^\s*toolchain:\s*\"([0-9.]+)\"" workspace)]
    (policy/ensure! pin "Missing Blood workspace toolchain pin" {})
    (spit (fs/file candidate "workspace.blood")
          (str "Workspace { toolchain: " (pr-str pin)
               ", members: " (json/generate-string candidate-packages) " }\n")))
  (doseq [path candidate-sources
          :let [from (fs/path root path) to (fs/path candidate path)]]
    (fs/create-dirs (fs/parent to))
    (if (fs/directory? from)
      (fs/copy-tree from to)
      (fs/copy from to))))

(defn prepare! [tmp config]
  (verify-pin! config)
  (let [tar (str (fs/path tmp "baseline.tar"))
        base (fs/create-dirs (fs/path tmp "baseline"))
        candidate (fs/create-dirs (fs/path tmp "candidate"))]
    ;; No Git worktree, reused VM store, or modifications to the developer's checkout.
    (command! root ["git" "archive" "--format=tar" "-o" tar (str (:baseline config) ":" source)])
    (command! base ["tar" "-xf" tar])
    (stage-candidate! candidate)
    {:baseline base :candidate candidate}))

(defn compiler! [dir role config]
  ;; The archived package predates toolchain pins and needs its original compiler.
  ;; The candidate selects its own toolchain through workspace.blood.
  (let [baseline? (= role :baseline)
        expected (if baseline? (:baseline-compiler config) (:compiler config))
        _ (policy/ensure! (re-matches #"\d+\.\d+\.\d+" (str expected))
                          "Missing or invalid Blood compiler pin" {:role role :required expected})
        env (if baseline? {"BLOOD_TOOLCHAIN" expected} {})
        version (str/trim (:out (command! dir ["blood" "--version"] env)))]
    (policy/ensure! (= ["blood" expected] (take 2 (str/split version #"\s+")))
                    "Blood compiler differs from the pin" {:role role :version version :required expected})
    {:dir dir :env env :version version}))

(defn build! [tmp role {:keys [dir env version]}]
  (let [exe (str (fs/path dir "jolt"))
        db (str (fs/path tmp (str "store-" (name role))))]
    (println "Building" (name role) "with" version (str/join " " flags))
    (flush)
    (command! dir (into ["blood" "--db" db] (concat flags ["-o" exe])) env)
    {:bin exe :db db :dir dir}))

(def guard-tests
  ["jolt_comp_edit_chain_fusion_and_fallbacks"
   "jolt_edit_guard_relocates_original_closure_across_vms"
   "jolt_jbc1_reserves_narrow_keyword_slots_across_protos"
   "jolt_jbc1_inlined_reduce_reserves_each_lookup_or_rolls_back"
   "jolt_comp_inline_reduce_requires_single_entry_and_proven_results"
   "jolt_vm_vector_window_crosses_leaves_and_survives_callback_edits_and_collection"
   "jolt_jit_sparkplug_indexed_callbacks_keep_captures_arity_and_steps"
   "jolt_wave2_owned_inplace_vector_arraymap_hamt_and_alloc_reduction"
   "jolt_rt_core_vector_fold_filters_and_terminal_lookups"
   "jolt_rt_core_numeric_fold_rechecks_helper_roots_and_captures"
   "jolt_jit_asm_code_pool_stats_and_epochs"])

(defn test-paths! [{:keys [dir db]}]
  (let [cmd (into ["blood" "--db" db "--json" "test" "--release" "--timeout" "60"]
                  (mapcat #(vector "-k" %) guard-tests))
        result (json/parse-string (:out (command! dir cmd)) true)
        names (mapv #(last (str/split (:name %) #"\.")) (:choices result))]
    (policy/ensure! (and (:ok result) (:release result)
                         (= (count guard-tests) (:passed result) (:picked result))
                         (= (set names) (set guard-tests)))
                    "Incomplete release guard tests" {:expected guard-tests :actual names})
    (println "Release guard tests passed:" (count names))
    names))

(defn runtimes! [tmp config chez guards?]
  (let [dirs (prepare! tmp config)
        baseline-compiler (compiler! (:baseline dirs) :baseline config)
        compiler (compiler! (:candidate dirs) :candidate config)
        chez-bin (some-> (fs/which chez) fs/absolutize str)]
    (policy/ensure! chez-bin "Chez Jolt executable unavailable" {:chez chez})
    (let [version (output root chez-bin "--version")
          _ (policy/ensure! (and (str/includes? (str/lower-case version) "jolt")
                                 (not (str/includes? (str/lower-case version) "blood")))
                            "Expected a Chez Jolt installation" {:version version})
          base (build! tmp :baseline baseline-compiler)
          candidate (build! tmp :candidate compiler)
          bins {:baseline (:bin base) :candidate (:bin candidate) :chez chez-bin}]
      {:bins bins
       :metadata
       {:compiler (:version compiler) :baseline-compiler (:version baseline-compiler)
        :flags flags :chez version :os (output root "uname" "-smr")
        :head (output root "git" "rev-parse" "HEAD")
        :changes (apply output root "git" "status" "--porcelain" "--" candidate-inputs)
        :sha256 (update-vals bins sha256)
        :guard-tests (when guards? (test-paths! candidate))}})))
