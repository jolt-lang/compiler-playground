(ns partial.main
  (:gen-class)
  (:require [clojure.string :as str]
            [partial.core :as core]
            [partial.util :as util]))

(util/record-init! "partial.main")

(defn- parse-seed [s default-val]
  (if (and s (not (str/blank? s)))
    (Long/parseLong s)
    default-val))

(defn- emit-trace! []
  (println (str "TRACE|" (str/join "," @util/init-trace)))
  (flush))

(defn- run-basic-once! [seed]
  (let [t0 (System/nanoTime)
        chk (core/run-basic seed)
        dt (- (System/nanoTime) t0)]
    (println (str "RESULT|basic|" dt "|" chk))
    (flush)
    chk))

(defn- invoke-optional-once! [label seed]
  (let [t0 (System/nanoTime)
        f (requiring-resolve 'partial.optional/run-optional)
        chk (f seed)
        dt (- (System/nanoTime) t0)]
    (println (str label "|" dt "|" chk))
    (flush)
    chk))

(defn- run-persistent! [default-seed]
  (println "READY|partial")
  (flush)
  (loop []
    (when-let [line (read-line)]
      (let [trimmed (str/trim line)]
        (when-not (str/blank? trimmed)
          (let [parts (vec (remove #(= "" %) (str/split trimmed #"\s+")))
                cmd (first parts)]
            (case cmd
              "basic"
              (let [seed (parse-seed (second parts) default-seed)
                    iters (parse-seed (nth parts 2 nil) 1)
                    t0 (System/nanoTime)
                    chk (if (= 1 iters)
                          (core/run-basic seed)
                          (core/run-batch seed iters))
                    dt (- (System/nanoTime) t0)]
                (println (str "RES|basic|" dt "|" chk))
                (flush))

              "optional"
              (let [seed (parse-seed (second parts) default-seed)]
                (invoke-optional-once! "RES|optional" seed))

              "optional-pair"
              (let [seed (parse-seed (second parts) default-seed)]
                (invoke-optional-once! "RES|optional-first" seed)
                (invoke-optional-once! "RES|optional-second" seed))

              "trace"
              (emit-trace!)

              "gc"
              (let [t0 (System/nanoTime)
                    _ (System/gc)
                    dt (- (System/nanoTime) t0)]
                (println (str "RES|gc|" dt "|ok"))
                (flush))

              "quit"
              nil

              (throw (ex-info (str "Unknown partial.main persistent command: " line)
                              {:line line})))))
        (when (not= "quit" trimmed)
          (recur))))))

(defn -main [& args]
  (let [mode (or (first args) "basic")
        seed (parse-seed (second args) 42)]
    (case mode
      "basic"
      (do
        (run-basic-once! seed)
        (emit-trace!))

      "optional"
      (do
        (run-basic-once! seed)
        (invoke-optional-once! "OPTIONAL|first" seed)
        (invoke-optional-once! "OPTIONAL|second" seed)
        (emit-trace!))

      "persistent"
      (run-persistent! seed)

      (throw (ex-info (str "Unknown partial.main mode: " mode) {:mode mode})))))
