#!/usr/bin/env bb
;; Translate committed trees without checking out files or touching the index.
(require '[babashka.process :as p] '[clojure.string :as str])

(defn stop! [message]
  (binding [*out* *err*] (println message))
  (System/exit 1))

(defn git [& args]
  (let [[opts args] (if (map? (first args)) [(first args) (rest args)] [{} args])
        {:keys [exit out err]} (apply p/sh opts "git" "-c" "core.quotePath=true" args)]
    (when-not (zero? exit) (stop! (str "git " (first args) " failed\n" err out)))
    (str/trim-newline out)))

;; ls-tree and mktree use the same quoting, modes and object IDs.
(defn entries [tree]
  (into {} (for [line (str/split-lines (git "ls-tree" tree))
                 :let [[info name] (str/split line #"\t" 2)]]
             [name info])))

(defn tree [items]
  (git {:in (apply str (for [[name info] items] (str info "\t" name "\n")))} "mktree"))

(defn directory [items] (str "040000 tree " (tree items)))
(def manifests ["workspace.blood" "package.lock"])
(def reserved (conj manifests "katamari"))

(defn standalone [pg]
  (let [compiler (entries (str pg ":light-cljs"))
        extras (select-keys (entries (str pg ":ci/light-cljs")) manifests)
        shared (get (entries pg) "katamari")]
    (when (or (some compiler reserved) (not= 2 (count extras))
              (not (str/starts-with? (or shared "") "040000 tree ")))
      (stop! "Expected top-level katamari/ and standalone manifests only in ci/light-cljs/"))
    (tree (assoc (merge compiler extras) "katamari" shared))))

(defn playground [pg merged tip]
  (let [files (entries merged)
        pin (git {:in (str tip "\n")} "hash-object" "-w" "--stdin")
        meta-dir (assoc (entries (str pg ":ci/light-cljs")) "upstream" (str "100644 blob " pin))]
    (when-not (and (every? files (conj reserved "package.blood"))
                   (str/starts-with? (files "katamari") "040000 tree "))
      (stop! "Merged tree is missing a required package or standalone workspace file"))
    (tree (assoc (entries pg)
                 "light-cljs" (directory (apply dissoc files reserved))
                 "katamari" (files "katamari")
                 "ci" (directory (assoc (entries (str pg ":ci")) "light-cljs"
                                        (directory (merge meta-dir (select-keys files manifests)))))))))

(defn commit [parent contents message]
  (if (= contents (git "rev-parse" (str parent "^{tree}")))
    parent
    (git "commit-tree" contents "-p" parent "-m" message)))

(defn integrate [pg base local ref]
  (let [tip (git "rev-parse" "--verify" "--end-of-options" (str ref "^{commit}"))]
    (when-not (= base (git "merge-base" base tip))
      (stop! "The upstream revision must contain the recorded import"))
    (let [merged (first (str/split-lines (git "merge-tree" "--write-tree" local tip)))
          combined (playground pg merged tip)]
      (when-not (= merged (standalone combined)) (stop! "Layout did not round-trip"))
      (commit pg combined (str "Import light-cljs " tip)))))

(defn sync-branch [pg op ref branch]
  (let [base (git "show" (str pg ":ci/light-cljs/upstream"))]
    (when-not (re-matches #"[0-9a-f]{40}" base) (stop! "Invalid upstream pin"))
    (when-not (zero? (:exit (p/sh "git" "cat-file" "-e" (str base "^{commit}"))))
      (stop! (str "Fetch the recorded light-cljs commit first: " base)))
    (let [local (commit base (standalone pg)
                        (str "Sync light-cljs and Katamari from compiler-playground " pg))
          result (if (= op "export") local (integrate pg base local ref))]
      (git "branch" "--" branch result)
      (println branch result))))

(let [[op ref :as args] *command-line-args*
      pg (git "rev-parse" "HEAD")]
  (when-not (= (count args) ({"tree" 1 "export" 2 "import" 3} op))
    (stop! "Usage: bb ci/light-cljs-sync.bb tree | export NEW_BRANCH | import UPSTREAM NEW_BRANCH"))
  (when-not (empty? (git "rev-parse" "--show-prefix")) (stop! "Run from the playground root"))
  (if (= op "tree")
    (println (standalone pg))
    (sync-branch pg op ref (last args))))
