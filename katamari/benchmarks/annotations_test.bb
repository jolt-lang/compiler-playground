(ns generated-project.annotations-test
  "Run against both generators, including the standalone light-cljs tree."
  (:require [clojure.set :as set]
            [clojure.string :as str]))

(alias 'gen 'generated-project.generate)
(alias 'oracle 'generated-project.oracle)

(defn- signed-sites [project]
  (set (for [{:keys [ns source]} (:files project)
             [_ nm] (re-seq #"(?m)^\(defn-? (\S+) \{::kt/sig " source)]
         [ns nm])))

(defn- strip-signatures [file]
  (update file :source
          #(-> %
               (str/replace "[katamari.types :as kt] " "")
               (str/replace #" \{::kt/sig \[:-> (?::int )+:infer\]\}" ""))))

(defn- generate [code & args]
  (gen/project (gen/parse-options (into ["unused" "--seed" "42" "--lines" "8k" "--code" code] args))))

(defn check-levels [watch-seed]
  (let [base (generate "R1")
        projects (mapv #(generate (str "A" %)) (range 4))
        sites (mapv signed-sites projects)
        n (get-in (peek projects) [:annotations :eligible])
        probe (generate "A3" "--annotation-mode" "probe")
        strict (generate "A3" "--annotation-mode" "probe" "--annotation-return" "int")]
    (assert (= (:files base) (:files (first projects))) "A0 must preserve every original byte")
    (assert (= [0 (quot (+ n 9) 10) (quot (inc n) 2) n] (mapv count sites)))
    (assert (every? #(= "run" (second %)) (sites 1)))
    (assert (= #{:boundary :api :kernel :private} (set (keys (get-in (peek projects) [:annotations :by-role])))))
    (assert (every? true? (map set/subset? sites (rest sites))))
    (assert (= (sites 2) (signed-sites (generate "A2"))))
    (assert (= (:files (peek projects)) (:files (gen/project (gen/parse-options
             ["unused" "--seed" "42" "--lines" "8k" "--preset" "type-hater" "--code" "a3"])))))
    (assert (set/subset? (peek sites) (signed-sites probe)))
    (assert (< n (count (signed-sites probe))))
    (assert (= (signed-sites probe) (signed-sites strict)))
    (assert (some #(str/includes? (:source %) "{::kt/sig [:-> :int :int]}") (:files strict)))
    (doseq [project (conj projects probe)]
      (assert (= (:model base) (:model project)))
      (assert (= (:files base) (mapv strip-signatures (:files project))))
      (assert (= (oracle/expected (:model base) 42 3) (oracle/expected (:model project) 42 3)))
      (assert (= (get-in project [:annotations :signed]) (count (signed-sites project))))))
  (doseq [args [["--code" "A4"] ["--code" "A3A1"] ["--annotation-mode" "probe"]
                ["--code" "A2" "--annotation-mode" "bad"] ["--code" "A3" "--annotation-return" "bad"]]]
    (assert (try (gen/parse-options (cons "unused" args)) false (catch Exception _ true)) (pr-str args)))
  ;; Pick a stream that really changes a signed kernel, not just neighbors.
  (let [opts (gen/parse-options ["unused" "--code" "A3R3" "--lines" "3k" "--seed" (str watch-seed)
                                 "--watch-steps" "15" "--watch-errors"])
        project (gen/project opts)
        edits (mapcat :edits (get-in project [:watch-stream :steps]))
        changes (filter #(some-> (:find %) (str/includes? "::kt/sig")) edits)]
    (assert (seq changes))
    (assert (every? #(str/includes? (:replace %) "::kt/sig") changes))
    (assert (= (:files project) (:files (gen/project (dissoc opts :watch-steps :watch-errors))))))
  true)
