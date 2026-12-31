;; Diagnostic companion to partial.main. Keep the extra clock reads out of
;; bench.bb's end-to-end optional timings. All durations are in nanoseconds.
(ns partial.resolve-probe
  (:require [partial.main]
            [partial.core :as core]
            [partial.util :as util]))

(defn measure-once [label seed]
  (let [start (System/nanoTime)
        f (requiring-resolve 'partial.optional/run-optional)
        resolved (System/nanoTime)
        checksum (f seed)
        done (System/nanoTime)]
    (println label (- resolved start) (- done resolved) checksum)
    (when-not (= checksum 294777874)
      (throw (ex-info "Unexpected optional checksum" {:checksum checksum})))
    f))

(defn measure-cached [n]
  (let [start (System/nanoTime)
        last-var (loop [i 0 v nil]
                   (if (< i n)
                     (recur (inc i) (requiring-resolve 'partial.optional/run-optional))
                     v))
        elapsed (- (System/nanoTime) start)]
    (println "CACHED" elapsed n)
    last-var))

(core/run-basic 42)
(when-not (= @util/init-trace ["partial.util" "partial.core" "partial.main"])
  (throw (ex-info "Unexpected eager initialization" {:trace @util/init-trace})))

(let [first-var (measure-once "FIRST" 42)
      second-var (measure-once "SECOND" 42)
      last-var (measure-cached 100000)]
  (when-not (and (identical? first-var second-var)
                 (identical? first-var last-var)
                 (= @util/init-trace ["partial.util" "partial.core" "partial.main" "partial.optional"]))
    (throw (ex-info "Unexpected Var or namespace initialization" {:trace @util/init-trace}))))
