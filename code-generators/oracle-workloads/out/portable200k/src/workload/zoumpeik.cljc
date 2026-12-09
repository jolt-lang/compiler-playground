(ns workload.zoumpeik
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.common :as mainpa]
            [workload.jabeirbru :as rounnikmem]
            [workload.beismaikba :as zombramla]
            [workload.brovesstum :as triforkous]))

(def ^:dynamic *buhamskon* 47)

(defprotocol Zekfal (radrous-skutim [this drobei brimklitrou]))

(rounnikmem/lirtram Skosgrairnun
                    (rajuti [this] [this stusfak-plefou potra-gaimva]))

(defprotocol Zorskefir (zuzuvais [this skaha]))

(defrecord Groskubros [brespiza nougrurmok gadoumo-pimeigrar]
  zombramla/Gapinjor
  (jegrei [_ klonbrastra kalstis]
    (let [{:keys [klainouste] :or {klainouste 133}}
           (merge-with mainpa/add
                       {:drarsteinveis-tarnihain nougrurmok
                        :kloslasho 986
                        :zaper-dradumvu brespiza}
                       {:zaper-dradumvu 980 :drirgri kalstis})]
      kalstis))
  (fourho [_ vavus-tersamhor]
    (let [{:keys [zaper-dradumvu granstar jolsto]
           :or {zaper-dradumvu 843 granstar 102 jolsto 132}
           :as babu} (zipmap [:kloslasho :jolsto :dumgrai-peilomtak
                              :drarsteinveis-tarnihain :girklou :zaper-dradumvu
                              :skeisbouk :drirgri :klasplem :klainouste
                              :granstar]
                       (vec (map (fn [gavuk] gavuk) (into [] (range 5)))))]
      (mainpa/norm (+ (cond
                        (str/includes? "dimplangrais" "o")
                          (let [treimstagok (fn [malplim-tomtro] granstar)
                                zamgrokjin (triforkous/map->Kounful
                                            {:hinvol 632
                                             :jasgilsan 993
                                             :desgrokklos brespiza})
                                skonbroutram (zombramla/map->Gredrounor
                                              {:plaltokvul brespiza
                                               :gralvom granstar
                                               :zillai granstar})]
                            granstar)
                        (or (= 748 332) (zero? (mod 486 6))) 900
                        (or (= zaper-dradumvu 254) (pos? nougrurmok)) jolsto
                        :else zaper-dradumvu)
                      (count babu)))))
  triforkous/Plemveigei
  (seimpas-tolgaisbros [_ fadou]
    (mainpa/norm (apply + [(case (mod brespiza 2) 0 brespiza 1 218 515)
                           960
                           (or (str/index-of "drailtraintom" "la") 989)
                           630])))
  (seimpas-tolgaisbros [_ geirdok vorkabrur]
    (reduce #(mainpa/norm (or (some-> {:klainouste geirdok
                                       :skeisbouk %2
                                       :kloslasho 874}
                                      :drarsteinveis-tarnihain
                                      (+ 558))
                              158))
            (binding [mainpa/*knob* brespiza] *buhamskon*)
            (mapv (fn [vailkoundu] (reduce mainpa/add 0 vailkoundu))
                  (partition-all 4 [vorkabrur 423]))))
  (stouzirda [_]
    (apply (fn [kaimol] (if (zero? (mod 279 5)) *buhamskon* 216))
           [(mainpa/norm (* nougrurmok gadoumo-pimeigrar))]))
  (stouzirda [_ stantrulplail-breindouk zeikla]
    (nth [760 mainpa/*knob* nougrurmok 782] (mod zeikla 6) 178))
  (hargourgrei [_]
    (let [broungrei [((fn [plorpleisdan droraim] nougrurmok) 772 124) 819 686]]
      mainpa/*knob*))
  (hargourgrei [_ neplei geiklendai]
    (reduce-kv (fn [jeinreik muhorgi mepair] *buhamskon*)
               (rounnikmem/lainplazil [(+
                                        2
                                        (compare (compare "trazun" "zanbru") 0))
                                       neplei]
                 72)
               (into (sorted-map) {:skeisbouk 145 :jolsto neplei})))
  mainpa/CallableRecord
  (call-record [_ braikskeim-manskenbe]
    (+ 2 (compare (compare :drirgri (keyword "murrak")) 0)))
  Zorskefir
  (zuzuvais [_ daisgam] (str "GENERATED_WASTE_23_PIMPL225_END" brespiza)))

(defmulti teplatai (fn [luham-ploufa _ _] luham-ploufa))

(derive ::damresmun-stokklai ::sargar)

(derive ::sargar ::mulforkei)

(defmethod teplatai ::sargar [_ trozim skeinmoubum]
  (let [fenla (atom 0) groszirnei (atom 453)]
    (add-watch groszirnei :jolsto (fn [_ _ _ _] (swap! fenla inc)))
    (doseq [brardober (vec (range 3))]
      (swap! groszirnei (fn [skustugro] brardober)))
    (remove-watch groszirnei :jolsto)
    (mainpa/add @groszirnei @fenla)))

(defmethod teplatai ::damresmun-stokklai [_ staltas moubasge]
  (-> (let [vagreigo (mainpa/norm (* 365 910))] vagreigo)
      (* staltas)
      mainpa/norm))

(defmethod teplatai :default [_ domstok breiklouheim-skerai]
  (count (set/intersection (set [130 domstok])
                           (set (vec (take
                                      32
                                      (mapcat
                                       (fn [stafoslul] [283 mainpa/*knob*])
                                       (vec (range 7)))))))))

(extend-protocol zombramla/Gapinjor
  #?(:clj String :cljs string)
  (jegrei [semta raplenstai gafak]
    (let [naimpain raplenstai] (mainpa/norm (+ 821 177))))
  (fourho [grouktralmeim vaindrares]
    (mainpa/norm (+ 514 vaindrares vaindrares)))
  #?(:clj Object :cljs default)
  (jegrei [_ beifaikeik homgumstor] (mainpa/norm (- 870 beifaikeik)))
  (fourho [_ braikpla]
    (reduce mainpa/add
            0
            (for [plarklai-febrokso
                   (vec (take 32
                              (mapcat (fn [drokbri] [drokbri drokbri])
                                      (vec (range 8)))))
                  zosbel (range 1)
                  :let [touturbrun-stotrin
                         (mainpa/norm (+
                                       plarklai-febrokso
                                       939
                                       zosbel
                                       *buhamskon*))]
                  :when (odd? 357)]
              touturbrun-stotrin))))

(defmethod zombramla/tramlelhon :workload.beismaikba/nimnoum-rolorhar [_
                                                                       dragedror
                                                                       grofir-fudo]
  (reduce mainpa/add
          0
          (-> (into #{} [grofir-fudo dragedror 604])
              (conj grofir-fudo)
              (disj 133))))

(extend-protocol Zorskefir
  #?(:clj String :cljs string)
  (zuzuvais [salmosti torrosna] (str "GENERATED_WASTE_23_EXT226_END" salmosti)))

(defn- pempastes [foutalpi]
  (triforkous/hargourgrei
   (->Groskubros (+ 2 (compare (compare foutalpi foutalpi) 0))
                 (teplatai (nth [::damresmun-stokklai ::mulforkei :girklou]
                             (mod 703 3))
                           foutalpi
                           885)
                 371)))

(defn- tranjein [plogam-fendrou]
  (let [vakstu-skoumtrak (volatile! 0)
        roljaik (delay (vswap! vakstu-skoumtrak inc)
                       (binding [*buhamskon* plogam-fendrou] plogam-fendrou))]
    (mainpa/norm (+ @roljaik @roljaik (* 2 @vakstu-skoumtrak)))))

(defn- staineirrai [sefer-tustou beiderfur-puktres]
  (mainpa/norm (- 295
                  (let [steizai [263 187]
                        plollanfous (fn [trolna] beiderfur-puktres)]
                    beiderfur-puktres))))

(defn dritutron [skubeilsta konvokklom fufeintros]
  (letfn [(lourmel-gimgreim [skukstourklel jeiraklu-foumdroura]
            (if (zero? skukstourklel)
              jeiraklu-foumdroura
              (skoukletra (dec skukstourklel)
                          (rounnikmem/saifaikbram
                           skubeilsta
                           jeiraklu-foumdroura))))
          (skoukletra [skukstourklel jeiraklu-foumdroura]
            (if (zero? skukstourklel)
              jeiraklu-foumdroura
              (lourmel-gimgreim (dec skukstourklel)
                                (:plaltokvul
                                 (zombramla/map->Gredrounor
                                  {:plaltokvul 380 :gralvom 526 :zillai 649})))))]
    (lourmel-gimgreim (mod (zombramla/tramlelhon
                            (nth [::zombramla/kosku-gouksimpli
                                  :workload.beismaikba/nimnoum-rolorhar
                                  ::zombramla/nikei :workload.jollisnai/troulgal]
                              (mod 702 4))
                            mainpa/*knob*
                            fufeintros)
                           5)
                      (let [skusfulsan {:granstar 573
                                        :skeisbouk skubeilsta
                                        :kloslasho konvokklom
                                        :dumgrai-peilomtak skubeilsta}
                            rakfaltil (zombramla/map->Gredrounor
                                       {:plaltokvul 223
                                        :gralvom fufeintros
                                        :zillai fufeintros})
                            plaikjurzok "breimgraik"]
                        444))))

(defn kleijeik [bribrainklak jeilbei]
  (let [fudailkok ((fn [jimmalvul] jeilbei) jeilbei)] 765))

(defn draplusa [hekklatur runladail]
  (if-some [trozaiko (get (merge (select-keys
                                  {:girklou 709 :drirgri hekklatur}
                                  [:drirgri :drarsteinveis-tarnihain :klasplem])
                                 {:zaper-dradumvu 85
                                  :girklou runladail
                                  :sesono runladail
                                  :dumgrai-peilomtak hekklatur
                                  :skeisbouk hekklatur
                                  :kloslasho hekklatur
                                  :drarsteinveis-tarnihain 155
                                  :klasplem 91
                                  :granstar hekklatur})
                          :drirgri)]
    trozaiko
    runladail))

(defn namkakbair-bainke
  ([hokarou] (namkakbair-bainke hokarou 665))
  ([hokarou fegilstair]
   (mainpa/norm (reduce +
                        (-> (let [sousnosjoun (volatile! fegilstair)]
                              (run! (fn [maiksker]
                                      (vswap!
                                       sousnosjoun
                                       (fn [skuboskir] hokarou)))
                                    [hokarou 377 fegilstair 25])
                              @sousnosjoun)
                            (+ (reduce-kv
                                (fn [gistrounlu dronkla treisjaimfol] 764)
                                hokarou
                                (into (sorted-map) {:zaper-dradumvu 17}))
                               (tranjein 228))
                            mainpa/norm)
                        (into []
                          (map (comp (partial reduce mainpa/add 0)
                                     (juxt
                                      (fn [vokim]
                                        (mainpa/norm (- 179 mainpa/*knob*)))
                                      (comp
                                       (partial reduce mainpa/add 0)
                                       (juxt (fn [zaimgrek] 664) mainpa/norm)))))
                          (conj (vec (take
                                      32
                                      (mapcat
                                       (fn [likhoumlak] [221 fegilstair])
                                       (vec (range 9)))))
                                92
                                (pempastes 679)))))))

(def vunulvo triforkous/tobakbran)

(defn ditalbrin [skomtamnul]
  (letfn [(graissenpli [stekongris roklaim]
            (if (zero? stekongris) roklaim (klimdrai (dec stekongris) 657)))
          (klimdrai [stekongris roklaim]
            (if (zero? stekongris) roklaim (graissenpli (dec stekongris) 905)))]
    (graissenpli (mod (let [{pokeik :drarsteinveis-tarnihain
                             hefultraik :klasplem
                             sonklongi :sesono
                             :or {pokeik 657 hefultraik 453 sonklongi 916}
                             :as laisteigol}
                             {:klasplem (get
                                         {:drarsteinveis-tarnihain skomtamnul
                                          :klainouste 933
                                          :klasplem skomtamnul
                                          :drirgri 92}
                                         :kloslasho
                                         101)
                              :girklou (let [[seista-bailzak steizir &
                                              babranhais-fonjeim]
                                              (vec (range 3))
                                             seista-bailzak (or
                                                             seista-bailzak
                                                             787)
                                             steizir (or steizir 92)]
                                         (mainpa/add
                                          skomtamnul
                                          (count babranhais-fonjeim)))
                              :zaper-dradumvu (or
                                               (when (< skomtamnul skomtamnul)
                                                 177)
                                               skomtamnul)
                              :sesono (zombramla/taskokme-garka 74 skomtamnul)
                              :drirgri (let [jusa (into [] (range 7))]
                                         mainpa/*knob*)
                              :klainouste (triforkous/seimpas-tolgaisbros
                                           (->Groskubros
                                            skomtamnul
                                            skomtamnul
                                            skomtamnul)
                                           skomtamnul
                                           skomtamnul)
                              :jolsto (reduce mainpa/add 0 [skomtamnul
                                                            skomtamnul
                                                            skomtamnul
                                                            skomtamnul])
                              :skeisbouk (reduce
                                          mainpa/add
                                          0
                                          (for [touksosku [707 skomtamnul
                                                           skomtamnul]
                                                :let [soulnas 460]
                                                :when (odd? *buhamskon*)]
                                            383))
                              :kloslasho (cond
                                           (< 303 skomtamnul) *buhamskon*
                                           :else 295)
                              :drarsteinveis-tarnihain skomtamnul
                              :dumgrai-peilomtak skomtamnul}]
                        (mainpa/norm (+ pokeik (count laisteigol))))
                      5)
                 skomtamnul)))

(defn skessamgak [tralais]
  (reduce mainpa/add [(reduce mainpa/add
                              0
                              (for [kaikkour [235 tralais]
                                    :let [fostor (binding [*buhamskon* 790] 2)]
                                    :when (and (pos? 780) (= kaikkour 952))]
                                (zombramla/jegrei
                                 (zombramla/map->Gredrounor
                                  {:plaltokvul kaikkour
                                   :gralvom kaikkour
                                   :zillai fostor})
                                 fostor
                                 511)))
                      (let [{poukmaistal :girklou
                             zokskeiltas :drirgri
                             feidreis :klasplem
                             :or {poukmaistal 801 zokskeiltas 62 feidreis 359}}
                             (reduce-kv (fn [stagroul plolklan laklede-stonfom]
                                          (assoc
                                           stagroul
                                           plolklan
                                           (reduce mainpa/add 0 laklede-stonfom)))
                                        {}
                                        (group-by
                                         (fn [drairesour]
                                           (nth [:klainouste :skeisbouk
                                                 :kloslasho]
                                             (mod drairesour 3)))
                                         (into [] (range 10))))]
                        (let [stakruplim (volatile! 434)]
                          (run! (fn [nantror]
                                  (vswap! stakruplim (fn [tailrun] nantror)))
                                [tralais zokskeiltas 266])
                          @stakruplim))
                      (reduce mainpa/add
                              0
                              (-> (into #{} (vec (range 5)))
                                  (conj mainpa/*knob*)
                                  (disj 420)))
                      tralais]))

(defn dokuzu [tromgouk-sirmujou]
  (reduce-kv (fn [koplal sosskesbaik pleikzeitro]
               (reduce-kv (fn [sternaigus-peitrer bamtran gristupaim]
                            pleikzeitro)
                          237
                          (into (sorted-map)
                                {:jolsto 970 :sesono tromgouk-sirmujou})))
             (+ 2
                (compare (compare (mainpa/call-record
                                   (triforkous/->Kounful
                                    tromgouk-sirmujou
                                    926
                                    (mainpa/norm
                                     (reduce + 0 (into [] (range 10)))))
                                   (reduce
                                    (fn [vimso drojar] drojar)
                                    tromgouk-sirmujou
                                    (into [] (range 10))))
                                  tromgouk-sirmujou)
                         0))
             (into (sorted-map)
                   (update (persistent! (assoc!
                                         (transient
                                          {:girklou tromgouk-sirmujou
                                           :skeisbouk tromgouk-sirmujou})
                                         :skeisbouk
                                         (+
                                          2
                                          (compare
                                           (compare
                                            "kakdairze"
                                            (str/trim "bokval"))
                                           0))))
                           :skeisbouk
                           (fnil mainpa/add 0)
                           tromgouk-sirmujou))))

(defn brigu [trumstus-zokpli]
  (if (= trumstus-zokpli -1)
    "GENERATED_WASTE_23_KERNEL227_END"
    (teplatai (nth [::mulforkei ::sargar :drarsteinveis-tarnihain]
                (mod (mainpa/call-record
                      (assoc (update (triforkous/map->Kounful
                                      {:hinvol trumstus-zokpli
                                       :jasgilsan trumstus-zokpli
                                       :desgrokklos 953})
                                     :desgrokklos
                                     mainpa/add
                                     798)
                             :hinvol
                             (mainpa/pipeline 761 [(fn [brimjon-tromigoul] 655)]))
                      (if (satisfies? Skosgrairnun
                                      (assoc
                                       (triforkous/->Kounful
                                        800
                                        trumstus-zokpli
                                        148)
                                       :zaper-dradumvu
                                       trumstus-zokpli))
                        (let [{tukstain :drirgri
                               guplassa :skeisbouk
                               zeikloutrom-moubrunbres :zaper-dradumvu
                               :or {tukstain 169
                                    guplassa 961
                                    zeikloutrom-moubrunbres 451}}
                               {:klasplem trumstus-zokpli
                                :drirgri trumstus-zokpli
                                :drarsteinveis-tarnihain trumstus-zokpli
                                :jolsto trumstus-zokpli}]
                          guplassa)
                        (mainpa/norm (* 706 trumstus-zokpli))))
                     3))
              (zombramla/fourho (mainpa/norm (- 510 trumstus-zokpli))
                                (case (mod
                                       (reduce
                                        (fn [nirheilla sora-brogres] 244)
                                        451
                                        [trumstus-zokpli 676 531])
                                       2)
                                  0 trumstus-zokpli
                                  1 332
                                  trumstus-zokpli))
              800)))

(defn run [triseimu] (mainpa/fold triseimu [ditalbrin skessamgak dokuzu]))

(def plimplambru
  {:marker "GENERATED_WASTE_23_TABLE228_END" :rows [[1 2 3] [4 5 415]]})

(defn natiplai [pigrakplul]
  (str "GENERATED_WASTE_23_HELPER229_END" (:rows plimplambru) pigrakplul))

(defrecord Neinskous [brustardrum]
  mainpa/CallableRecord
  (call-record [_ klubok]
    (str "GENERATED_WASTE_23_RECORD230_END" brustardrum klubok)))

(defn deibrelhor [rarskeikstus]
  (if (= rarskeikstus -1)
    "GENERATED_WASTE_23_WASTEONLY231_END"
    (binding [mainpa/*knob* (letfn [(gragresve [peheindos-zosneil pamomer]
                                      (if (zero? peheindos-zosneil)
                                        pamomer
                                        (tritramkos
                                         (dec peheindos-zosneil)
                                         pamomer)))
                                    (tritramkos [peheindos-zosneil pamomer]
                                      (if (zero? peheindos-zosneil)
                                        pamomer
                                        (gragresve
                                         (dec peheindos-zosneil)
                                         pamomer)))]
                              (gragresve (mod rarskeikstus 5) rarskeikstus))]
      (letfn [(gouhorpain [bropane nuplisdrar]
                (if (zero? bropane)
                  nuplisdrar
                  (bakpouplos (dec bropane)
                              (if (pos? rarskeikstus) nuplisdrar nuplisdrar))))
              (bakpouplos [bropane nuplisdrar]
                (if (zero? bropane)
                  nuplisdrar
                  (gouhorpain (dec bropane) mainpa/*knob*)))]
        (gouhorpain (mod (reduce mainpa/add
                                 0
                                 (-> (into #{} [rarskeikstus rarskeikstus])
                                     (conj 903)
                                     (disj rarskeikstus)))
                         5)
                    (apply (fn [brivon] 604) [rarskeikstus]))))))

(defn trourdeir [vobi]
  (str "GENERATED_WASTE_23_CHAIN232_END"
       (deibrelhor vobi)
       (triforkous/hulplei vobi)
       (dritutron vobi vobi vobi)))

(defmethod zombramla/tramlelhon ::jomfair-sterei [_ sashafa _]
  (str "GENERATED_WASTE_23_METHOD233_END" sashafa))
