(ns generated-project.annotations
  "Shared by the Jolt and light-cljs workload generators. Select sites after
  generation so neither the random stream nor the line budget depends on A."
  (:require [clojure.string :as str]))

(defn validate-options [{:keys [profile annotation-mode annotation-return] :as opts}]
  (when (and (or annotation-mode annotation-return) (nil? (get-in profile [:segments :A])))
    (throw (ex-info "Annotation options require an A level (--code A0..A3 or a type preset)" {})))
  (when-not (contains? #{nil "checked" "probe"} annotation-mode)
    (throw (ex-info "--annotation-mode must be checked or probe" {})))
  (when-not (contains? #{nil "infer" "int"} annotation-return)
    (throw (ex-info "--annotation-return must be infer or int" {})))
  opts)

;; The model is integer-in/integer-out. A single live arity is not enough
;; for a positive benchmark: a generated operation can require proofs about
;; its intermediate values. Keep a conservative, backend-independent grammar
;; here. Never filter a site based on whether the compiler happened to pass.
(def ^:private ordinary-ops
  #{:lit :local :dyn :call :get :field :api-call :sum :last :set :proto
    :satisfies :rinvoke :binding :let :index-of :vlit :vrange :vconj
    :vtake :vdrop :vsort :vdistinct :vinterleave :vtransient :vfor
    :mlit :mzip :mmerge :mselect :mrec :slit :sstr :sjoin :sreplace
    :klit :kmake :rnew :hiccup :dyn-hashmap :argc :or-local :assoc-in-trie})

(defn- supported? [nodes params caller-ns]
  (let [numeric? #(or (= :lit (:op %))
                      (and (= :local (:op %)) (contains? params (:name %))))]
    (every? (fn [{:keys [op x xs a b i v]}]
              (case op
                :count (#{:slit :sstr :vlit :mlit} (:op x))
                :add (every? numeric? xs)
                (:sub :mul) (every? numeric? [a b])
                ;; These forms index a literal vector with (mod i n).
                (:case-lit :kpick :const-lookup :multi :isa) (numeric? i)
                :nth (and (= :vlit (:op v)) (numeric? i))
                ;; The two compilers know the record factories installed
                ;; in the current namespace. Imported factories may be opaque.
                :rassoc (and (= :rnew (:op x)) (= caller-ns (first (:r x))))
                (:case :condp) (numeric? x)
                (ordinary-ops op)))
            nodes)))

(defn- candidates [files model infos node-seq direct?]
  (let [apis (set (mapcat :api infos))
        kernels (set (mapcat :kernels (:workers model)))]
    (concat
     (for [{:keys [ns role]} files :when (#{:worker :group} role)]
       {:ref [ns "run"] :role :boundary :arity 1
        ;; Jolt F0 unrolls the worker fold into arithmetic on kernel results.
        :supported? (or (= :group role) (not direct?))})
     (for [[ref {:keys [arities macro]}] (:fns model)
           :when (and (not macro) (= 1 (count arities)))
           :let [{:keys [params rest body]} (first arities)]
           :when (not rest)]
       {:ref ref :arity (count params)
        :role (cond (apis ref) :api (kernels ref) :kernel :else :private)
        :supported? (supported? (node-seq body) (set params) (first ref))}))))

(defn- external-calls [model node-seq]
  (set (for [[[caller _] f] (:fns model)
             {:keys [body]} (:arities f)
             node (node-seq body)
             :when (= :call (:op node))
             :let [ref (get (:aliases model) (:fn node) (:fn node))]
             :when (not= caller (first ref))]
         ref)))

(defn- select-sites [seed level eligible model node-seq]
  (case level
    0 []
    3 eligible
    (let [n (count eligible)
          target (quot (+ n 9) 10)
          ;; Break ties within each tier by seed, then by fully qualified name.
          ordered (sort-by (fn [{:keys [ref]}] [(hash [seed ref]) ref]) eligible)
          runs (filter #(= :boundary (:role %)) ordered)
          ;; F0 can leave too few eligible run functions. Fill the remaining
          ;; boundary slots with APIs actually called from other namespaces.
          first-tier (take target
                           (lazy-cat runs
                                     (let [calls (external-calls model node-seq)]
                                       (filter #(and (= :api (:role %)) (calls (:ref %))) ordered))))]
      (if (= level 1)
        first-tier
        (take (quot (inc n) 2)
              (concat first-tier
                      (sort-by (comp {:api 0 :kernel 1 :boundary 2 :private 3} :role)
                               (remove (set first-tier) ordered))))))))

(defn- signature [arity ret]
  (str " {::kt/sig [:-> " (apply str (repeat arity ":int ")) ":" ret "]}"))

(defn describe [{:keys [level mode return candidates eligible signed]}]
  (format "A%d signed %d/%d eligible functions (%d candidates, %s mode, :%s returns)."
          level signed eligible candidates (name mode) (name return)))

;; Both printers emit a top-level defn name on its first line. Inserting
;; only an attr map preserves the spelling and layout of the original body.
;; Apply exactly the same edit to the before/after text used for watch and undo.
(defn- decorate-source [source signatures]
  (-> source
      (str/replace-first "(:require " "(:require [katamari.types :as kt] ")
      (str/replace #"(?m)^\(defn-? ([^\s]+)"
                   (fn [[prefix nm]] (str prefix (get signatures nm))))))

(defn- decorate-edit [by-path {:keys [path] :as edit}]
  (if-let [sigs (get by-path path)]
    (reduce (fn [e k] (if (get e k) (update e k decorate-source sigs) e))
            edit [:find :replace :content])
    edit))

(defn decorate [{:keys [files model watch-stream] :as project}
                {:keys [seed profile annotation-mode annotation-return]
                 :or {annotation-mode "checked" annotation-return "infer"}}
                infos node-seq]
  (if-let [level (get-in profile [:segments :A])]
    (let [sites (candidates files model infos node-seq (= 0 (get-in profile [:segments :F])))
          eligible (if (= annotation-mode "probe") sites (filter :supported? sites))
          signed (select-sites seed level eligible model node-seq)
          by-ns (reduce (fn [m {:keys [ref arity]}] (assoc-in m ref (signature arity annotation-return)))
                        {} signed)
          by-path (into {} (for [{:keys [ns path]} files :when (by-ns ns)] [path (by-ns ns)]))
          annotate (fn [{:keys [path source] :as file}]
                     (if-let [sigs (by-path path)]
                       (let [updated (decorate-source source sigs)]
                         (when-not (and (str/includes? updated "[katamari.types :as kt]")
                                        (= (count sigs) (count (re-seq #"::kt/sig " updated))))
                           (throw (ex-info "Annotation site did not match rendered definitions" {:path path})))
                         (assoc file :source updated))
                       file))
          stats {:level level :mode (keyword annotation-mode) :return (keyword annotation-return)
                 :candidates (count sites) :eligible (count eligible) :signed (count signed)
                 :by-role (into (sorted-map) (frequencies (map :role signed)))}]
      (cond-> (assoc project :files (mapv annotate files) :annotations stats)
        watch-stream
        (update-in [:watch-stream :steps]
                   (fn [steps] (mapv #(update % :edits (fn [es] (mapv (partial decorate-edit by-path) es))) steps)))))
    project))
