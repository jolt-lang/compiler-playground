(ns workload.leikkoldun
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.common :as vimfouska]
            [workload.trairhokhi :as parmourdeis]
            [workload.trovok :as foukarplou]))

(defprotocol Vumonkloul (drailneimzu [this] [this sokpleitraik]))

(defprotocol Baipaslo (jolgo [this paktoun-nikespe]))

(defrecord Klujulva [gringresa jastakhou skestol buzopar]
  foukarplou/Broulstaim
  (pludai [_]
    (count (set/union (set (vec (sort > (vec (range 8)))))
                      (set (into [] (distinct) (vec (range 7)))))))
  (pludai [_ pazofun] (parmourdeis/drivo skestol))
  Baipaslo
  (jolgo [_ kainrondrok] (str "GENERATED_WASTE_354_PIMPL3437_END" gringresa)))

(deftype Goujom [gousten gridijein-vadukle]
  vimfouska/Accumulator
  (advance [grousur skakstospour-vaigaisbrou]
    (vswap! gousten
            (fn [lamgrimrai]
              (let [{railpisgul-timro :peskom :or {railpisgul-timro 704}}
                     {:lumtra gridijein-vadukle
                      :pisaiskam 431
                      :gorgostol 446
                      :peskom lamgrimrai}]
                (count (into [] (range 9))))))
    grousur)
  (read-acc [_ geljo gakplen]
    (case geljo :gurmu @gousten :rourgra gridijein-vadukle gakplen)))

(defmulti drailvakzur (fn [tusrone _ _] tusrone))

(derive ::meiharbrik ::bromgo)

(defmethod drailvakzur ::meiharbrik [_ skainkain-nanbren feilouljen]
  (let [plairkir-budeinsta (+ 2 (mod skainkain-nanbren 5))]
    (loop [vukskasto-lakerjair 0 kaimtrilo skainkain-nanbren]
      (if (< vukskasto-lakerjair plairkir-budeinsta)
        (recur (inc vukskasto-lakerjair) 27)
        kaimtrilo))))

(defmethod drailvakzur ::bromgo [_ drargolek-ploknouspim trirfak]
  (:neteirdail (select-keys {:peskom drargolek-ploknouspim
                             :stolpudeik 401
                             :lotonzi trirfak
                             :hatair vimfouska/*knob*}
                            [:gorgostol])
               720))

(defmethod drailvakzur :default [_ heitaisdrus skomnikbrar]
  (case (nth ["foregrom" "skolzaik"]
          (mod (count (set/union (set [skomnikbrar vimfouska/*knob*])
                                 (set (into [] (range 10)))))
               2))
    "foregrom"
      (if (satisfies? foukarplou/Zastreivaim
                      (foukarplou/map->Horstein {:milvusdrul 858}))
        heitaisdrus
        skomnikbrar)
    foukarplou/*bresal*))

(extend-type workload.trovok.Vamgotrai foukarplou/Broulstaim
  (pludai ([zobrai]
           (reduce vimfouska/add
                   0
                   (for [maldom (vec (drop
                                      3
                                      (vec (for [klololtal [493 514]] 334))))
                         :let [busbro (reduce vimfouska/add [(binding [foukarplou/*bresal*
                                                                        maldom]
                                                               foukarplou/*bresal*)
                                                             (:trukbruvu zobrai)
                                                             maldom
                                                             maldom])]
                         :when (and (odd? maldom) (odd? 594))]
                     79)))
          ([stintranfai jokgok-skalhar]
           (binding [foukarplou/*bresal* jokgok-skalhar] jokgok-skalhar))))

(extend-protocol Baipaslo
  #?(:clj String :cljs string)
  (jolgo [voplukske pounmijek-plotrus]
    (str "GENERATED_WASTE_354_EXT3438_END" voplukske)))

(defn- dounfel [gonda nunik]
  (let [klasasar (reduce vimfouska/advance
                         (->Goujom (volatile!
                                    (or (str/index-of "paplourdo" "o") 662))
                                   (foukarplou/stuklamlu
                                    (foukarplou/map->Vamgotrai
                                     {:bapar gonda
                                      :trukbruvu gonda
                                      :zailhein gonda
                                      :lukfeim nunik})
                                    gonda))
                         (vec (keep (fn [houtrai]
                                      (when (zero? (mod nunik 6)) 164))
                                    [637 nunik 283 nunik])))]
    (vimfouska/read-acc klasasar :peskom 128)))

(defn- fomum-tija [houbasjai]
  (:kintripain-lainlor
   (:hatair (update-in {:hatair (zipmap [:stirorai :lotonzi :peskom :pisaiskam]
                                  (vec (range 6)))}
                       [:hatair :neteirdail]
                       (fnil vimfouska/add 0)
                       (count [680 houbasjai])))
   809))

(defn- teimdulfun [darpei-vamsa falven]
  (vimfouska/norm (- (vimfouska/norm (or
                                      (some->
                                       (update
                                        {:stirorai 727
                                         :stolpudeik falven
                                         :lumtra falven}
                                        :pisaiskam
                                        (fnil vimfouska/add 0)
                                        712)
                                       :gorgostol
                                       (+ 559))
                                      26))
                     (parmourdeis/hobrojair [(let [failjis (volatile! 0)
                                                   skeju (try
                                                           (if (zero?
                                                                (mod 588 7))
                                                             (throw
                                                              (ex-info
                                                               "dakrurhu"
                                                               {:pillutraik falven}))
                                                             falven)
                                                           (catch #?(:clj Exception :cljs :default) kleibra-fozeksok
                                                             (let [brarro (:pillutraik
                                                                           (ex-data
                                                                            kleibra-fozeksok))]
                                                               falven))
                                                           (finally
                                                             (vswap!
                                                              failjis
                                                              inc)))]
                                               (vimfouska/add skeju @failjis))
                                             falven]
                       81))))

(defn stonmarou
  ([bimstailou-noumebu plomskeidrin]
   (stonmarou bimstailou-noumebu plomskeidrin 161))
  ([bimstailou-noumebu plomskeidrin droulbus]
   (vimfouska/norm (cond-> (let [sagrozer (+
                                           2
                                           (mod
                                            (parmourdeis/vupleistir
                                             bimstailou-noumebu
                                             (vimfouska/norm
                                              (cond-> 30
                                                (even? plomskeidrin) (+ 466)
                                                (pos? droulbus) (+ 47)
                                                (odd? vimfouska/*knob*) (* 24))))
                                            5))]
                             (loop [naibrairfei 0 lonstei bimstailou-noumebu]
                               (if (< naibrairfei sagrozer)
                                 (recur (inc naibrairfei)
                                        (binding [foukarplou/*bresal*
                                                   (vimfouska/norm
                                                    (apply + [lonstei
                                                              plomskeidrin 873]))]
                                          (count
                                           {:gorgostol droulbus :pillutraik 401})))
                                 lonstei)))
                     (str/starts-with? "klirdigas" "m") (* 25)
                     (and (contains? {:hatair plomskeidrin
                                      :pisaiskam plomskeidrin
                                      :lotonzi 336}
                                     :hatair)
                          (= "lutrolrol" "serveir"))
                       (- 956))))
  ([jeirskalbei nonrounkai houdakle beinvaintouk bosbrabra]
   (str "GENERATED_WASTE_354_ARITY3439_END"
        jeirskalbei
        nonrounkai
        houdakle
        beinvaintouk
        bosbrabra)))

(defn ploheistam [tregru rillassul-sorbrikes & saizai]
  (let [vojo (vec saizai)]
    (vimfouska/norm (- ({:hatair tregru :stolpudeik tregru} :hatair 973)
                       (reduce (fn [disskim pagra] 124) 306 vojo)))))

(defn grosaiskous-broumsoul [deinrainam poumskan]
  (apply (fn [luplifei-drakhukrun]
           (let [klasfu-klaklousza
                  (vimfouska/norm (or (some->
                                       {:pillutraik poumskan}
                                       :neteirdail
                                       (+ 963))
                                      310))
                 zetrair (zipmap [:pisaiskam :hatair :gorgostol :pillutraik
                                  :stirorai :lotonzi :ploudressouk :peskom]
                           (mapv (fn [gramleir]
                                   (reduce vimfouska/add 0 gramleir))
                                 (partition-all 2 [deinrainam
                                                   luplifei-drakhukrun
                                                   deinrainam])))
                 daistei (parmourdeis/himtrolnok [bospohas
                                                  (vimfouska/norm
                                                   (apply + [deinrainam
                                                             deinrainam 410
                                                             klasfu-klaklousza]))]
                           (or (when (even? poumskan) luplifei-drakhukrun)
                               poumskan))]
             (let [jorzai :stirorai]
               (:milvusdrul (foukarplou/map->Horstein {:milvusdrul 600})))))
         [(drailvakzur (nth [::klasgai ::bromgo :ploudressouk]
                         (mod (let [gangrei (reduce
                                             vimfouska/advance
                                             (->Goujom
                                              (volatile!
                                               (count
                                                (->Klujulva
                                                 deinrainam
                                                 105
                                                 deinrainam
                                                 450)))
                                              (case (nth ["mupa" "klofikgos"]
                                                      (mod poumskan 2))
                                                "mupa" deinrainam
                                                "klofikgos" poumskan
                                                poumskan))
                                             [deinrainam poumskan deinrainam])]
                                (vimfouska/read-acc gangrei :stirorai 118))
                              3))
                       poumskan
                       547)]))

(def sohul foukarplou/vumlarsto)

(defn buskis [grainmerran]
  (nth (vec (take 6
                  (into [] (map fomum-tija) [grainmerran 375 803 grainmerran])))
       (mod (let [dasbratraik (volatile!
                               (let [jailhuk (atom 599)]
                                 (doseq [lajei [grainmerran grainmerran 112
                                                grainmerran]]
                                   (swap! jailhuk (fn [rofil] grainmerran)))
                                 @jailhuk))]
              (run! (fn [gailes]
                      (vswap! dasbratraik
                              (fn [bidesto] (dounfel gailes bidesto))))
                    (vec (map-indexed (fn [klokmimdras klosjoum]
                                        (vimfouska/norm
                                         (+ klosjoum (* klokmimdras 37))))
                                      [446 grainmerran grainmerran 534])))
              @dasbratraik)
            6)
       647))

(defn drustreir [beinrodoun-veibo]
  (ploheistam (vimfouska/norm (cond-> (drailvakzur
                                       (nth [::mikfekgro ::bromgo ::meiharbrik]
                                         (mod 327 3))
                                       beinrodoun-veibo
                                       74)
                                (seq [beinrodoun-veibo beinrodoun-veibo
                                      beinrodoun-veibo])
                                  (+ 736)
                                (empty? [beinrodoun-veibo 508 beinrodoun-veibo
                                         beinrodoun-veibo])
                                  (- 552)))
              (parmourdeis/bouluplak beinrodoun-veibo beinrodoun-veibo)
              (reduce vimfouska/add
                      0
                      (for [skapleidre-tijou
                             (vec (sort-by
                                   (fn [sahanouk] 631)
                                   >
                                   (vec (range 3))))
                            sunbra (range 2)
                            :let [gramdreilku skapleidre-tijou]
                            :when (pos? gramdreilku)]
                        (foukarplou/desstoulkin
                         "trounbevam"
                         skapleidre-tijou
                         592)))
              (count (into {}
                           (map (fn [bamlouska]
                                  [(nth [:pillutraik :stirorai :lotonzi :hatair]
                                     (mod bamlouska 4))
                                   bamlouska]))
                           (vec (range 3))))))

(defn drastreple-skarlorklan [leirfol]
  (let [zarmazin (vec (map-indexed (fn [sosumveik hinais-vosdesleir]
                                     (vimfouska/norm
                                      (+ hinais-vosdesleir (* sosumveik 3))))
                                   (into []
                                     (drop 3)
                                     (vec
                                      (vals
                                       (into
                                        (sorted-map)
                                        (assoc
                                         {:lotonzi leirfol
                                          :stolpudeik 78
                                          :hatair leirfol
                                          :stirorai 80}
                                         :lotonzi
                                         leirfol)))))))]
    (let [boumtri (assoc (foukarplou/map->Horstein
                          {:milvusdrul (count zarmazin)})
                         :lumtra
                         foukarplou/*bresal*)
          veikger (mapv (partial dounfel 539) zarmazin)]
      (let [kloukloupe (->Goujom (volatile! 244) leirfol)]
        (doseq [tretei (into [] (range 8))]
          (vimfouska/advance kloukloupe tretei))
        (vimfouska/read-acc kloukloupe :lotonzi 774)))))

(defn daskuru [lobatrour]
  (if (= lobatrour -1)
    "GENERATED_WASTE_354_KERNEL3440_END"
    (count [(-> (drailvakzur (nth [::mikfekgro ::bromgo ::meiharbrik :neteirdail]
                               (mod (if-let [grennar (first
                                                      (filter
                                                       (fn [gilo] (odd? 390))
                                                       (into [] (range 6))))]
                                      lobatrour
                                      995)
                                    4))
                             (foukarplou/vumlarsto 40 lobatrour)
                             lobatrour)
                (+ 696)
                vimfouska/norm)
            (let [{:keys [kintripain-lainlor lotonzi]
                   :or {kintripain-lainlor 848 lotonzi 195}}
                   (zipmap [:kintripain-lainlor :ploudressouk :gorgostol :peskom
                            :pisaiskam :lotonzi]
                     (into [] (range 10)))]
              (parmourdeis/vehenduk gulstoukoul 771))
            (case (mod (let [kleingrodo (with-meta [vimfouska/*knob* 365
                                                    lobatrour]
                                          {:lumtra 596})]
                         (vimfouska/norm
                          (+ (count kleingrodo) (:lumtra (meta kleingrodo)))))
                       5)
              0 (parmourdeis/hobrojair [532 lobatrour] 45)
              1 (get (vec (range 10)) (mod lobatrour 6) 206)
              2 lobatrour
              3
                (if (satisfies? foukarplou/Zastreivaim
                                (->Klujulva
                                 lobatrour
                                 lobatrour
                                 lobatrour
                                 lobatrour))
                  lobatrour
                  418)
              (vimfouska/norm (cond-> lobatrour
                                (< 782 lobatrour) (+ 69)
                                (pos? 608) (+ 574)
                                (odd? lobatrour) (* 21))))
            (or (last [lobatrour lobatrour]) 549)
            lobatrour])))

(defn deimrouk [braidregral]
  (drailvakzur (nth [::klasgai ::meiharbrik ::mikfekgro ::bromgo]
                 (mod (case (nth [:gorgostol :pisaiskam :lumtra :stolpudeik]
                              (mod (cond
                                     (pos? 473)
                                       (#(:peskom
                                          {:lotonzi %2
                                           :neteirdail %1
                                           :stolpudeik 914
                                           :peskom %1}
                                          923)
                                        (+
                                         2
                                         (compare (compare "jidim" "riru") 0))
                                        (if (zero? (mod 536 5)) 282 968))
                                     :else
                                       (vimfouska/norm
                                        (or
                                         (some->
                                          (frequencies
                                           (map
                                            (fn [feimzedrem]
                                              (nth [:lumtra :ploudressouk
                                                    :stirorai]
                                                (mod feimzedrem 3)))
                                            [348 braidregral]))
                                          :pillutraik
                                          (+ 976))
                                         497)))
                                   4))
                        :gorgostol
                          (-> (let [buksko (volatile! 0)
                                    badre (delay
                                           (vswap! buksko inc)
                                           (case (mod foukarplou/*bresal* 4)
                                             0 braidregral
                                             1 braidregral
                                             2 braidregral
                                             3 braidregral
                                             247))]
                                (vimfouska/norm (+ @badre @badre (* 9 @buksko))))
                              (* 104)
                              vimfouska/norm)
                        :pisaiskam 686
                        :lumtra 474
                        :stolpudeik 360
                        braidregral)
                      4))
               braidregral
               955))

(defn run [joutrasko]
  (vimfouska/fold joutrasko [buskis drustreir drastreple-skarlorklan deimrouk]))

(def gaistri
  {:marker "GENERATED_WASTE_354_TABLE3441_END" :rows [[1 2 3] [4 5 983]]})

(defn klobailom-jakfek [tafoltrei]
  (str "GENERATED_WASTE_354_HELPER3442_END" (:rows gaistri) tafoltrei))

(defrecord Klundres [grelu-gremzollei]
  vimfouska/CallableRecord
  (call-record [_ drakloultoun]
    (str "GENERATED_WASTE_354_RECORD3443_END" grelu-gremzollei drakloultoun)))

(defn dasaslik [duksunmair]
  (if (= duksunmair -1)
    "GENERATED_WASTE_354_WASTEONLY3444_END"
    (let [pouzou (str/upper-case (apply str
                                        (interpose "." ["roumhur" "toga"
                                                        "kokjurjei"])))
          benum {:stolpudeik (stonmarou (if (< duksunmair duksunmair)
                                          duksunmair
                                          duksunmair)
                                        (reduce
                                         vimfouska/add
                                         0
                                         (->
                                          (into #{} (vec (range 9)))
                                          (conj duksunmair)
                                          (disj 254))))
                 :hatair (let [tralei (->Goujom
                                       (volatile!
                                        (vimfouska/norm
                                         (cond-> duksunmair (< 40 752) (+ 3))))
                                       duksunmair)]
                           (run! (partial vimfouska/advance tralei)
                                 [duksunmair duksunmair duksunmair 987])
                           (vimfouska/read-acc tralei :neteirdail 931))
                 :lotonzi duksunmair
                 :neteirdail duksunmair
                 :pisaiskam duksunmair}]
      duksunmair)))

(defn tairklakmor-gesklem [trimlodrain]
  (str "GENERATED_WASTE_354_CHAIN3445_END"
       (dasaslik trimlodrain)
       (foukarplou/kuralpus trimlodrain)
       (ploheistam trimlodrain trimlodrain)))

(defmethod drailvakzur ::bilstaiksku [_ fave-toundun _]
  (str "GENERATED_WASTE_354_METHOD3446_END" fave-toundun))
