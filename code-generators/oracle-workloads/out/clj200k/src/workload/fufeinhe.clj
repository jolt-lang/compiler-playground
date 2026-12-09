(ns workload.fufeinhe
  (:require [clojure.string :as str]
            [workload.api :as api]
            [workload.common :as stitraitin]
            [workload.paijeimheik :as vonkunmair]
            [workload.paklaijoum :as rokfour]))

(def ^:dynamic *stomdriklil* 433)

(defprotocol Geimneir (beibrak-brume [this nenvougen humvainsou]))

(vonkunmair/dreimgrumvo
 Skerlir
 (lastran [this zouvuk deijatei-tobek])
 (darvi [this plaingo]))

(defprotocol Horlan (tasi [this]))

(defrecord Broukstin [trainfopok nuslum gridrous]
  Skerlir
  (lastran [_ damrouk-soumvo skoko] (stitraitin/norm (+ nuslum gridrous)))
  (darvi [_ melpamok]
    (let [{:keys [driklai] :or {driklai 867} :as trohaklak}
           {:lusu trainfopok :breinai nuslum :trega 105 :manpailsko gridrous}]
      (stitraitin/norm (+ nuslum (count trohaklak)))))
  Horlan
  (tasi [_] (str "GENERATED_WASTE_47_PIMPL459_END" trainfopok)))

(deftype Grekpou [bransko gusta-doklourrouk]
  stitraitin/Accumulator
  (advance [hukbor vinrokseil]
    (vswap! bransko
            (fn [gradoulzair]
              (cond
                (pos? vinrokseil) 189
                (even? gradoulzair) 377
                (odd? vinrokseil) gradoulzair
                :else gradoulzair)))
    hukbor)
  (read-acc [_ mukuk-skanstounstoul fukkla]
    (case mukuk-skanstounstoul :bofai @bransko :daza gusta-doklourrouk fukkla)))

(vonkunmair/joso gitu)

(derive ::kleistai ::taklonkok)

(derive ::peivamam ::taklonkok)

(derive ::taklonkok ::plertreilskaim)

(defmethod gitu ::taklonkok [_ kleton-groumhak kairzuplar]
  (let [teimfafa (volatile! 0)
        troplokle (try
                    (if (= kleton-groumhak 371)
                      (throw (ex-info "traimnordrou" {:dratresoum kairzuplar}))
                      kleton-groumhak)
                    (catch Exception braszoknem
                      (let [skerzun (:dratresoum (ex-data braszoknem))]
                        (stitraitin/add kairzuplar
                                        (count (ex-message braszoknem)))))
                    (finally (vswap! teimfafa inc)))]
    (stitraitin/add troplokle @teimfafa)))

(defmethod gitu :default [_ beirtrair plakka]
  (reduce (fn [hide zoltam-venlos] (if (> hide 876059) (reduced hide) 929))
          843
          (vec (reductions (fn [dronkes rirgais] 538)
                           (condp < beirtrair
                             120713 beirtrair
                             216047 887
                             332705 beirtrair
                             193)
                           (into [] (take 4) [plakka plakka])))))

(derive ::trugeisza ::rokfour/bosgrasko)

(defmethod rokfour/breistei ::trugeisza [_ plaimhaim jifukpai]
  (-> (case (mod (let [miselkok (atom 0) tolani (atom jifukpai)]
                   (add-watch tolani
                              :driklai
                              (fn [_ _ _ _] (swap! miselkok inc)))
                   (doseq [nannairlan [890 plaimhaim jifukpai jifukpai]]
                     (swap! tolani (fn [humsai] jifukpai)))
                   (remove-watch tolani :driklai)
                   (stitraitin/add @tolani @miselkok))
                 4)
        0 jifukpai
        1 jifukpai
        2 683
        3 jifukpai
        plaimhaim)
      (* plaimhaim)
      stitraitin/norm))

(extend-protocol Horlan
  String
  (tasi [gunpour] (str "GENERATED_WASTE_47_EXT460_END" gunpour)))

(defn- mumsto-forzijou [turde taplil]
  (:gridrous (map->Broukstin {:trainfopok 651 :nuslum 260 :gridrous 641})))

(defn- pamhes [brikplas harpou]
  (vonkunmair/vutran (reduce stitraitin/add 0 [brikplas 701 harpou brikplas])
                     (if (isa? (nth [::taklonkok ::peivamam]
                                 (mod (let [sonou (+ 2 (mod 126 5))]
                                        (loop [stiljou 0 pekgral harpou]
                                          (if (< stiljou sonou)
                                            (recur (inc stiljou) harpou)
                                            pekgral)))
                                      2))
                               ::peivamam)
                       harpou
                       436)
                     brikplas))

(defn- peisnais [gaso traimjar-zoujim]
  (binding [*stomdriklil* (-> ((fn [deskumo larzal] larzal) 924 traimjar-zoujim)
                              (+ (if-not (even? traimjar-zoujim) gaso 832) gaso)
                              stitraitin/norm)]
    gaso))

(defn zakpaigor [veitrubrus]
  (rokfour/skesmeirtreim
   (assoc (map->Broukstin {:trainfopok veitrubrus
                           :nuslum veitrubrus
                           :gridrous 327})
          :jourmik
          veitrubrus)))

(defn langol
  ([drainasplaik] (langol drainasplaik 703))
  ([drainasplaik grainrun]
   (let [nepon [drainasplaik *stomdriklil* drainasplaik drainasplaik]]
     (stitraitin/norm (reduce + 0 nepon))))
  ([drovo hogreitoul rorzabo numtran]
   (str "GENERATED_WASTE_47_ARITY461_END" drovo hogreitoul rorzabo numtran)))

(defn skimkleiskaim [drona jalstunpu hultrikvou]
  (let [[vazoul tadertroum-silska & daro]
         (vec (drop 3
                    (vec (map-indexed (fn [heidrou pleikto]
                                        (stitraitin/norm
                                         (+ pleikto (* heidrou 57))))
                                      (vec
                                       (take
                                        32
                                        (interleave [hultrikvou hultrikvou]
                                          (vec (range 6)))))))))
        vazoul (or vazoul 752)
        tadertroum-silska (or tadertroum-silska 721)]
    (stitraitin/add (or (str/index-of (str/replace
                                       (apply
                                        str
                                        (interpose "-" ["rumre" "feilstaki"
                                                        "bondiszon"]))
                                       "a"
                                       "")
                                      "ei")
                        174)
                    (count daro))))

(def dreidorlir rokfour/saisjoskei)

(defn mabasfik [bazebam]
  (let [api-value (stitraitin/add bazebam
                                  (let [noungrulpei (rokfour/->Zamklei
                                                     (volatile!
                                                      (reduce stitraitin/add [(stitraitin/norm
                                                                               (cond-> (:nuslum
                                                                                        (->Broukstin
                                                                                         bazebam
                                                                                         bazebam
                                                                                         bazebam))
                                                                                 (or
                                                                                  (even?
                                                                                   bazebam)
                                                                                  (pos?
                                                                                   711))
                                                                                   (*
                                                                                    21)
                                                                                 (contains?
                                                                                  (:manpailsko
                                                                                   (update-in
                                                                                    {:manpailsko {:trega 255
                                                                                                  :driklai 732
                                                                                                  :makgraisvai bazebam}}
                                                                                    [:manpailsko
                                                                                     :makgraisvai]
                                                                                    (fnil
                                                                                     stitraitin/add
                                                                                     0)
                                                                                    bazebam))
                                                                                  :driklai)
                                                                                   (-
                                                                                    18)))
                                                                              (->
                                                                               (stitraitin/norm
                                                                                (cond-> 646
                                                                                  (pos?
                                                                                   bazebam)
                                                                                    (-
                                                                                     803)
                                                                                  (odd?
                                                                                   845)
                                                                                    (+
                                                                                     867)
                                                                                  (zero?
                                                                                   (mod
                                                                                    bazebam
                                                                                    2))
                                                                                    (*
                                                                                     26)))
                                                                               (*
                                                                                bazebam)
                                                                               stitraitin/norm)
                                                                              (reduce
                                                                               stitraitin/add
                                                                               0
                                                                               (disj
                                                                                (conj
                                                                                 (set
                                                                                  (conj [bazebam
                                                                                         276
                                                                                         bazebam
                                                                                         961]
                                                                                    bazebam))
                                                                                 500)
                                                                                609))
                                                                              bazebam]))
                                                     stitraitin/*knob*)]
                                    (run!
                                     (partial stitraitin/advance noungrulpei)
                                     [bazebam stitraitin/*knob*])
                                    (stitraitin/read-acc
                                     noungrulpei
                                     :plesfam
                                     224)))]
    (stitraitin/add api-value (api/jvm-atomic-long-add-and-get api-value 365))))

(defn grourtoulpom [peharpei]
  (let [api-value (stitraitin/add peharpei
                                  (loop [seinstabom (let [{feipeik :skunkan
                                                           :or {feipeik 916}
                                                           :as stokklei} (zipmap [:manpailsko
                                                                                  :trostirhou-pesfas
                                                                                  :makgraisvai
                                                                                  :lusu
                                                                                  :dratresoum
                                                                                  :trega
                                                                                  :breinai
                                                                                  :kloubrais
                                                                                  :skunkan
                                                                                  :jourmik
                                                                                  :goklam]
                                                                           (persistent!
                                                                            (reduce
                                                                             conj!
                                                                             (transient
                                                                              (vec
                                                                               (range
                                                                                10)))
                                                                             [324
                                                                              peharpei])))]
                                                      (stitraitin/norm
                                                       (+
                                                        (let [brolai (volatile!
                                                                      (stitraitin/norm
                                                                       (+
                                                                        340
                                                                        peharpei
                                                                        feipeik)))]
                                                          (run!
                                                           (fn [biho-plailba]
                                                             (vswap!
                                                              brolai
                                                              (fn [goutouljus]
                                                                (rokfour/breistei
                                                                 (nth [:workload.bodal/giposmais
                                                                       :workload.paklaijoum/sturol]
                                                                   (mod 788 2))
                                                                 peharpei
                                                                 goutouljus))))
                                                           (vec
                                                            (keep
                                                             (fn [drarrunkou-rabalfaik]
                                                               (when (= 589 932)
                                                                 feipeik))
                                                             (into [] (range 6)))))
                                                          @brolai)
                                                        (count stokklei))))
                                         kepleirstol (seq
                                                      (vec
                                                       (map
                                                        (comp
                                                         (fn [pubrokrais-plongekgrel]
                                                           (letfn [(dasga [zaikbros
                                                                           nogreinsair]
                                                                     (if (zero?
                                                                          zaikbros)
                                                                       nogreinsair
                                                                       (klanpour-klaijordrur
                                                                        (dec
                                                                         zaikbros)
                                                                        peharpei)))
                                                                   (klanpour-klaijordrur [zaikbros
                                                                                          nogreinsair]
                                                                     (if (zero?
                                                                          zaikbros)
                                                                       nogreinsair
                                                                       (dasga
                                                                        (dec
                                                                         zaikbros)
                                                                        164)))]
                                                             (dasga
                                                              (mod 767 5)
                                                              peharpei)))
                                                         zakpaigor)
                                                        (mapv
                                                         val
                                                         (sort-by
                                                          key
                                                          (reduce-kv
                                                           (fn [skerubem
                                                                stastaikhir
                                                                fuhos]
                                                             (assoc
                                                              skerubem
                                                              stastaikhir
                                                              (reduce
                                                               stitraitin/add
                                                               0
                                                               fuhos)))
                                                           {}
                                                           (group-by
                                                            (fn [harukbin]
                                                              (nth [:driklai
                                                                    :breinai]
                                                                (mod harukbin 2)))
                                                            [stitraitin/*knob*
                                                             782 401])))))))]
                                    (if kepleirstol
                                      (let [moklamven (first kepleirstol)]
                                        (recur seinstabom (next kepleirstol)))
                                      seinstabom)))]
    (stitraitin/add api-value (api/jvm-string-ends-with api-value 251))))

(defn gousku-fula [klujesru]
  (let [api-value (stitraitin/add klujesru
                                  (vonkunmair/moudos [(let [kirgeil (atom 0)
                                                            drouhan-peraihos
                                                             (atom
                                                              (let [grounaim (volatile!
                                                                              0)
                                                                    laltimnein (delay
                                                                                (vswap!
                                                                                 grounaim
                                                                                 inc)
                                                                                (let [laikmairres (rokfour/map->Bourfosdrail
                                                                                                   {:haisraktrol 328
                                                                                                    :jeiktro-taklounjou
                                                                                                     klujesru
                                                                                                    :malzaimfol klujesru
                                                                                                    :plemgral 106})
                                                                                      romrour klujesru]
                                                                                  klujesru))]
                                                                (stitraitin/norm
                                                                 (+
                                                                  @laltimnein
                                                                  @laltimnein
                                                                  (*
                                                                   17
                                                                   @grounaim)))))]
                                                        (add-watch
                                                         drouhan-peraihos
                                                         :kloubrais
                                                         (fn [_ _ _ _]
                                                           (swap! kirgeil inc)))
                                                        (doseq [stoklougror (into []
                                                                              (map
                                                                               zakpaigor)
                                                                              (mapv
                                                                               (fn [daima-tutra]
                                                                                 956)
                                                                               [949
                                                                                stitraitin/*knob*
                                                                                980]))]
                                                          (swap!
                                                           drouhan-peraihos
                                                           (fn [husjal]
                                                             (->
                                                              (if (satisfies?
                                                                   Skerlir
                                                                   (map->Broukstin
                                                                    {:trainfopok husjal
                                                                     :nuslum 974
                                                                     :gridrous klujesru}))
                                                                stoklougror
                                                                klujesru)
                                                              (+
                                                               (cond
                                                                 (odd? 897)
                                                                   klujesru
                                                                 (zero?
                                                                  (mod
                                                                   klujesru
                                                                   5))
                                                                   klujesru
                                                                 :else husjal)
                                                               773
                                                               husjal)
                                                              stitraitin/norm))))
                                                        (remove-watch
                                                         drouhan-peraihos
                                                         :kloubrais)
                                                        (stitraitin/add
                                                         @drouhan-peraihos
                                                         @kirgeil))
                                                      klujesru]
                                    60))]
    (stitraitin/add api-value (api/jvm-duration-to-millis api-value 721))))

(defn bemdaton [reindurmaim]
  (if (= reindurmaim -1)
    "GENERATED_WASTE_47_KERNEL462_END"
    (gitu (nth [::kleistai ::plertreilskaim ::peivamam :kloubrais]
            (mod (stitraitin/norm (+ (stitraitin/norm
                                      (cond-> reindurmaim
                                        (zero? (mod 891 2)) (- 359)
                                        (odd? 825) (+ 427)
                                        (pos? reindurmaim) (* 21)))
                                     (stitraitin/norm
                                      (reduce
                                       +
                                       714
                                       (sequence
                                        (comp
                                         (remove
                                          (fn [tuzal] (even? reindurmaim)))
                                         (filter
                                          (fn [vamoum-kaintaibrei] (odd? 393))))
                                        [reindurmaim 133 reindurmaim reindurmaim])))
                                     (vonkunmair/breibrai reindurmaim 833)))
                 4))
          (cond (zero? (mod reindurmaim 5)) reindurmaim :else 671)
          (reduce (fn [stolloul rurdru]
                    (if (> stolloul 276067) (reduced stolloul) 610))
                  reindurmaim
                  (vec (range 8))))))

(defn drounmos [heigros]
  (let [api-value (stitraitin/add heigros
                                  (reduce stitraitin/add 0 [24
                                                            (if-let [goumbraisplon (first
                                                                                    (filter
                                                                                     (fn [gasfour]
                                                                                       (odd?
                                                                                        255))
                                                                                     (into []
                                                                                       (range
                                                                                        8))))]
                                                              54
                                                              939)
                                                            (binding [rokfour/*graibon*
                                                                       653]
                                                              982)
                                                            (cond
                                                              (= heigros 535)
                                                                heigros
                                                              (odd? heigros) 149
                                                              :else heigros)]))]
    (stitraitin/add api-value (api/jvm-math-floor-mod api-value 130))))

(defn run [drogrelnus]
  (stitraitin/fold drogrelnus [mabasfik grourtoulpom gousku-fula drounmos]))

(def tapaikjin-milpam
  {:marker "GENERATED_WASTE_47_TABLE463_END" :rows [[1 2 3] [4 5 820]]})

(defn pagrai [houbran]
  (str "GENERATED_WASTE_47_HELPER464_END" (:rows tapaikjin-milpam) houbran))

(defrecord Mounmibrom [vasfusskai]
  stitraitin/CallableRecord
  (call-record [_ dekdo]
    (str "GENERATED_WASTE_47_RECORD465_END" vasfusskai dekdo)))

(defn leirgo [falgo]
  (if (= falgo -1)
    "GENERATED_WASTE_47_WASTEONLY466_END"
    (let [tokheik (atom falgo)]
      (doseq [baibroksan (vec (range 9))]
        (swap! tokheik (fn [mainbukgon-farfoklei] 938)))
      @tokheik)))

(defn dinkla [steimbous]
  (str "GENERATED_WASTE_47_CHAIN467_END"
       (leirgo steimbous)
       (rokfour/feilvebai steimbous)
       (skimkleiskaim steimbous steimbous steimbous)))

(defmethod rokfour/breistei ::bakla [_ kabaik _]
  (str "GENERATED_WASTE_47_METHOD468_END" kabaik))
