(ns core-match-exp.measure
  (:require [clojure.string :as str]
            [core-match-exp.common :as common]))

(defn- load-kernels [engine]
  (case engine
    "stock"    (do (require 'core-match-exp.workloads)
                   @(resolve 'core-match-exp.workloads/kernels))
    "jolt-lib" (do (require 'core-match-exp.workloads-jolt)
                   @(resolve 'core-match-exp.workloads-jolt/kernels))
    (throw (ex-info (str "Unknown engine: " engine) {:engine engine}))))

(defn- parse-args [args]
  (loop [[a & more] args opts {:engine "stock" :scale 1}]
    (cond
      (nil? a) opts
      (= a "--engine") (recur (rest more) (assoc opts :engine (first more)))
      (= a "--scale")  (recur (rest more) (assoc opts :scale (parse-long (first more))))
      :else (throw (ex-info (str "Unknown argument: " a) {:arg a})))))

(defn -main [& args]
  (let [{:keys [engine scale]} (parse-args args)
        kernels (load-kernels engine)
        by-id   (into {} (map (juxt :id identity) common/profile-specs))]
    (println "workload-ready")
    (flush)
    (loop [batch nil]
      (when-let [signal (read-line)]
        (cond
          (str/starts-with? signal "prepare ")
          (let [pid   (str/trim (subs signal 8))
                spec  (get by-id pid)
                f     (get kernels pid)
                iters (* scale (:iters spec))]
            (when-not (and spec f)
              (throw (ex-info (str "Unknown profile: " pid) {:profile pid})))
            (println "prepared")
            (flush)
            (recur (fn []
                     (let [sink (volatile! nil)
                           t0   (System/nanoTime)]
                       (dotimes [_ iters] (vreset! sink (f)))
                       (let [dt (- (System/nanoTime) t0)]
                         [(common/value-checksum @sink) dt])))))

          (= signal "run")
          (do
            (prn (batch))
            (flush)
            (recur batch))

          :else
          (throw (ex-info "Unknown runner signal" {:signal signal})))))))
