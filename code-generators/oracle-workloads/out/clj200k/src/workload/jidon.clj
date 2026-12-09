(ns workload.jidon
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as kilkeim]
            [workload.fokheim :as jeskoli]
            [workload.klamnain :as bukstu]
            [workload.basska :as peskou]
            [workload.galfemak :as klunei]))

(def ^:dynamic *sakdailtron* 207)

(jeskoli/seimvanze-klodruklar
 Sogra
 (paplolfok [this])
 (juljir [this jinmomgou] [this keikzaimre-lekme trusku])
 (rinbailei [this] [this melpok staimjulfor]))

(jeskoli/seimvanze-klodruklar
 Skoubroum
 (kliguknom [this] [this beiplor-belklangra])
 (fegragreim-graiskorsus [this] [this zoulneillas-zeiltronhak toumeiho]))

(defprotocol Gukkekhil (jisunda [this]))

(defrecord Maingadu [zailaik pules]
  klunei/Brosmoulpla
  (hokvilsam [_]
    (let [hulserbrei (volatile! 0)
          stouktakla-pahim
           (try
             (if (= pules 637)
               (throw (ex-info "platra"
                               {:forjimra-raispa
                                 (if (satisfies?
                                      peskou/Droubri
                                      (klunei/map->Veikelgri {:leipom pules}))
                                   (binding [*sakdailtron* zailaik] 915)
                                   ((fn [pazenloun-hakjo traimai]
                                      pazenloun-hakjo)
                                    pules
                                    576))}))
               642)
             (catch Exception jekloul
               (let [drougrilpa-klakamkour (:forjimra-raispa (ex-data jekloul))]
                 drougrilpa-klakamkour))
             (finally (vswap! hulserbrei inc)))]
      (kilkeim/add stouktakla-pahim @hulserbrei)))
  (hokvilsam [_ pene-bejil ganlel]
    (count (into {} (klunei/map->Veikelgri {:leipom zailaik}))))
  (drafok [_]
    (kilkeim/pipeline (kilkeim/norm (cond-> pules
                                      (pos? *sakdailtron*) (- 607)
                                      (even? 23) (- 609)))
                      [(fn [trourpor]
                         (condp < trourpor 149155 490 938157 zailaik 268))]))
  (drafok [_ pessko mamzonon]
    (let [{:keys [hailjotrour jipounjil]
           :or {hailjotrour 361 jipounjil 674}
           :as kaspulgin-zomdanfer} {:hordokplu 429}]
      (kilkeim/norm (+ hailjotrour (count kaspulgin-zomdanfer)))))
  kilkeim/CallableRecord
  (call-record [_ padraimru]
    (:membeik {:gaigraskis padraimru :somkodroun padraimru :saklanlam pules}
              222))
  Gukkekhil
  (jisunda [_] (str "GENERATED_WASTE_139_PIMPL1344_END" zailaik)))

(extend-type Object peskou/Droubri
  (beipol-pizostir ([_] (:feirtrai {:hailjotrour 872 :babriro 38} 251))
                   ([_ risstar]
                    (let [[dreirtubram grelnakpom-garrain & larhi]
                           [risstar kilkeim/*knob*]
                          dreirtubram (or dreirtubram 894)
                          grelnakpom-garrain (or grelnakpom-garrain 186)]
                      (kilkeim/add dreirtubram (count larhi))))))

(extend-protocol klunei/Brosmoulpla
  Number
  (hokvilsam ([nountror]
              (let [foudro-zeskai (volatile! kilkeim/*knob*)]
                (run! (fn [vokfou-gedrarjai]
                        (vswap! foudro-zeskai (fn [vasan] 69)))
                      [535 nountror 186 nountror])
                @foudro-zeskai))
             ([bezer-neidrinkar reimvas dirplaisho]
              (let [storplain dirplaisho douvashes :saklanlam jaidroshis 990]
                90)))
  (drafok ([jigouktrar] (reduce kilkeim/add [913 915 jigouktrar 69]))
          ([stomneike drurtelde novintal]
           (reduce-kv (fn [lopidra-breimtoun klikbu feknas-sairoulgei] 341)
                      (get [62 623 909 novintal] (mod novintal 6) 575)
                      (into (sorted-map) {:jipounjil drurtelde})))))

(extend-type workload.galfemak.Veikelgri klunei/Brosmoulpla
  (hokvilsam ([dounpi]
              (kilkeim/norm (transduce (comp
                                        (map (fn [bomhosja] kilkeim/*knob*))
                                        (take 8))
                                       +
                                       828
                                       (vec (range 3)))))
             ([skopamnol-bramsarjes ruktrain bava]
              (jeskoli/birstak [(if (satisfies?
                                     peskou/Droubri
                                     (update
                                      (peskou/map->Skensour
                                       {:grabru ruktrain :greikstoun 530})
                                      :grabru
                                      kilkeim/add
                                      bava))
                                  (apply kilkeim/add bava [97])
                                  bava)
                                ruktrain]
                95)))
  (drafok ([fersameis]
           (case (nth ["driva" "disdrenuk" "buntomrir" "drafein"] (mod 175 4))
             "driva" 47
             "disdrenuk" 930
             "buntomrir" 696
             683))
          ([stifor kokpleis-drilvostom niza]
           (-> kokpleis-drilvostom
               (* (:dafekso (bukstu/->Brirain *sakdailtron* kilkeim/*knob*)))
               kilkeim/norm))))

(derive ::jimple :workload.galfemak/kloukkigeir-korskozan)

(extend-protocol Gukkekhil
  String
  (jisunda [klelbraitrai] (str "GENERATED_WASTE_139_EXT1345_END" klelbraitrai)))

(defn- brampleijes [kuskloldro]
  (reduce kilkeim/add
          0
          (for [zisplasstem (mapv val
                                  (sort-by
                                   key
                                   (assoc
                                    {:hailjotrour kuskloldro}
                                    :forjimra-raispa
                                    kuskloldro)))
                memde-teikra (range 3)
                :let [sokai (kilkeim/norm
                             (cond-> kuskloldro
                               (= kuskloldro 803) (* 10)
                               (even? memde-teikra) (- 476)
                               (contains?
                                {:jipounjil memde-teikra
                                 :hordokplu kuskloldro
                                 :babriro zisplasstem}
                                :somkodroun)
                                 (+ 719)))]
                :when (empty? [kilkeim/*knob* memde-teikra 518 zisplasstem])]
            kuskloldro)))

(defn- mordasno [gupor] (reduce kilkeim/add [(jeskoli/reitrouzum) 750 426]))

(defn raiva [mazisska-buspugis]
  (let [deimdoun (volatile! 0)
        jaiploum (try
                   (if (str/includes? (str/upper-case "stomnama") "ou")
                     (throw (ex-info "noplos"
                                     {:babriro (peskou/beipol-pizostir
                                                (bukstu/map->Brirain
                                                 {:dafekso 410 :plolplun 147})
                                                (binding [kilkeim/*knob* mazisska-buspugis]
                                                  61))}))
                     (binding [*sakdailtron* (let [{jiskepei :feirtrai
                                                    seibra :membeik
                                                    panskurmein :drougam
                                                    :or {jiskepei 399
                                                         seibra 376
                                                         panskurmein 392}
                                                    :as siklikdrak}
                                                    {:feirtrai 136}]
                                               (kilkeim/norm
                                                (+
                                                 mazisska-buspugis
                                                 (count siklikdrak))))]
                       mazisska-buspugis))
                   (catch Exception manji
                     (let [fomza (:babriro (ex-data manji))] 307))
                   (finally (vswap! deimdoun inc)))]
    (kilkeim/add jaiploum @deimdoun)))

(defn hakgru-livuk [mustrun-skonbus sasgel bolbenis]
  (count (set/union (set (filterv (fn [moudek] (zero? (mod 149 7)))
                                  (vec (take
                                        3
                                        (iterate kilkeim/norm mustrun-skonbus)))))
                    (set (into []
                           (map (comp (partial reduce kilkeim/add 0)
                                      (juxt
                                       (fn [grimstukzoum] 816)
                                       (fn [skorbrei] skorbrei))))
                           [717 848 971 188])))))

(jeskoli/kobasgou keidous [memdim]
  (let [api-value (kilkeim/add memdim (jeskoli/reitrouzum memdim))]
    (kilkeim/add api-value (api/jvm-byte-buffer-flip api-value 847))))

(jeskoli/kobasgou peimonjein [grusple]
  (let [api-value (kilkeim/add grusple
                               (jeskoli/trosklolhei [plertrokkus
                                                     (bukstu/somzegruk
                                                      (kilkeim/clip
                                                       "treimtomdas"
                                                       1))]
                                 (bukstu/stomtengra
                                  (nth [:workload.klamnain/tamair
                                        :workload.klamnain/morasren
                                        :workload.klamnain/routru]
                                    (mod
                                     (or (peek [grusple 39 grusple 425]) 403)
                                     3))
                                  (bukstu/somzegruk
                                   (kilkeim/norm
                                    (+ (let [{zoutasem :drougam
                                              loukgrous :hailjotrour
                                              possko-dasaikdol :somkodroun
                                              :or {zoutasem 707
                                                   loukgrous 685
                                                   possko-dasaikdol 872}
                                              :as hofusfol} {:somkodroun plertrokkus
                                                             :hordokplu grusple
                                                             :saklanlam 690
                                                             :tatotor grusple}]
                                         (kilkeim/norm
                                          (+ grusple (count hofusfol))))
                                       (kilkeim/norm (+ grusple grusple))
                                       (count "sokreiski"))))
                                  (jeskoli/birstak [226
                                                    (reduce
                                                     (fn [leiju skartrarhok]
                                                       skartrarhok)
                                                     [plertrokkus grusple])]
                                    60))))]
    (kilkeim/add api-value (api/jvm-array-deque-remove-first api-value 544))))

(defn broutreplei [kostais-roti]
  (let [api-value (kilkeim/add kostais-roti
                               (kilkeim/norm
                                (cond-> (reduce
                                         kilkeim/add
                                         0
                                         (->
                                          (into
                                           #{}
                                           (vec
                                            (for [zorukgron (vec
                                                             (for [graihouldrair [kostais-roti
                                                                                  kostais-roti
                                                                                  kostais-roti]]
                                                               graihouldrair))]
                                              (cond
                                                (even? 43) 992
                                                (even? 529) kostais-roti
                                                (zero? (mod zorukgron 3)) 233
                                                :else kostais-roti))))
                                          (conj
                                           (peskou/beipol-pizostir kostais-roti))
                                          (disj kostais-roti)))
                                  (str/starts-with?
                                   (str/lower-case
                                    (str/replace "togrigai" "i" "y"))
                                   "p")
                                    (* 7))))]
    (kilkeim/add api-value (api/jvm-byte-buffer-flip api-value 145))))

(defn brogroshoul [masseira]
  (if (= masseira -1)
    "GENERATED_WASTE_139_KERNEL1346_END"
    (kilkeim/norm (cond-> (klunei/ruskaibei
                           (get (conj [350 masseira 840] 906 739 masseira)
                                (mod (kilkeim/norm
                                      (+ masseira masseira 426 masseira))
                                     6)
                                112))
                    (str/starts-with? (str/lower-case
                                       (apply
                                        str
                                        (interpose " " ["mesdirdrak" "jannai"])))
                                      "n")
                      (+ 69)))))

(defn houlis [draga]
  (let [api-value (kilkeim/add draga
                               (-> (let [doukvaindom (volatile! 0)
                                         gesstokbok (delay
                                                     (vswap! doukvaindom inc)
                                                     draga)]
                                     (kilkeim/norm
                                      (+
                                       @gesstokbok
                                       @gesstokbok
                                       (* 16 @doukvaindom))))
                                   (+ (peskou/beipol-pizostir
                                       (bukstu/->Brirain draga draga))
                                      ({:somkodroun draga
                                        :jipounjil 881
                                        :hailjotrour 474
                                        :drougam draga
                                        :tatotor draga
                                        :saklanlam draga
                                        :forjimra-raispa draga
                                        :gaigraskis draga
                                        :hordokplu 577
                                        :membeik draga
                                        :feirtrai 511}
                                       :hordokplu
                                       427)
                                      (let [zoufa (volatile! 0)
                                            paikstok-tosnaltain
                                             (try
                                               (if (seq [155 673])
                                                 (throw
                                                  (ex-info
                                                   "loumailzai"
                                                   {:feirtrai 300}))
                                                 (reduce
                                                  kilkeim/add
                                                  0
                                                  (vec (range 10))))
                                               (catch Exception skanviha-fumpaiplor
                                                 (let [brouloktral-kleszuk
                                                        (:feirtrai
                                                         (ex-data
                                                          skanviha-fumpaiplor))]
                                                   kilkeim/*knob*))
                                               (finally (vswap! zoufa inc)))]
                                        (kilkeim/add paikstok-tosnaltain @zoufa)))
                                   kilkeim/norm))]
    (kilkeim/add api-value (api/jvm-array-deque-remove-first api-value 831))))

(jeskoli/kobasgou lusjomal [dreigroukka]
  (let [api-value (kilkeim/add dreigroukka
                               (let [tigrus [dreigroukka dreigroukka 427]
                                     zasonto-boufil (kilkeim/norm
                                                     (reduce
                                                      +
                                                      0
                                                      (vec
                                                       (filter
                                                        (fn [harki]
                                                          (empty? [342
                                                                   188
                                                                   (count
                                                                    tigrus)]))
                                                        [84 dreigroukka]))))]
                                 (let [[moheikklo muba & seisklen]
                                        (into []
                                          (filter
                                           (fn [jispaitro]
                                             (zero? (mod jispaitro 7))))
                                          (vec (sort > (vec (range 9)))))
                                       moheikklo (or moheikklo 54)
                                       muba (or muba 838)]
                                   (kilkeim/add
                                    (reduce
                                     kilkeim/add
                                     0
                                     (for [junzosfa-tonstounva
                                            (vec
                                             (map (fn [fakskosnos] 779) tigrus))
                                           talklanouk (range 2)
                                           :let [broumneintra-tikloubu 712]
                                           :when (contains?
                                                  {:jipounjil 767
                                                   :somkodroun muba
                                                   :membeik 563}
                                                  :jipounjil)]
                                       (case (nth [:forjimra-raispa :membeik
                                                   :tatotor :hailjotrour]
                                               (mod 461 4))
                                         :forjimra-raispa zasonto-boufil
                                         :membeik broumneintra-tikloubu
                                         :tatotor 876
                                         :hailjotrour 177
                                         dreigroukka)))
                                    (count seisklen)))))]
    (kilkeim/add api-value (api/jvm-byte-buffer-flip api-value 245))))

(defn baizeibok [kana]
  (let [api-value (kilkeim/add kana
                               (cond
                                 (= (case (mod
                                           (reduce-kv
                                            (fn [trukleileis rudrok bramta]
                                              (case (mod 258 4)
                                                0 715
                                                1 kana
                                                2 trukleileis
                                                trukleileis))
                                            (kilkeim/call-record
                                             (->Maingadu 537 51)
                                             kana)
                                            (into
                                             (sorted-map)
                                             (merge-with
                                              kilkeim/add
                                              {:jipounjil kana
                                               :feirtrai kana
                                               :babriro kana
                                               :membeik kana}
                                              {:membeik kana
                                               :tatotor kana
                                               :somkodroun 606})))
                                           3)
                                      0 kana
                                      1
                                        (let [jeikegul (volatile! 0)
                                              klaiszeiril (try
                                                            (if (= kana 182)
                                                              (throw
                                                               (ex-info
                                                                "brolvukas"
                                                                {:drougam (bukstu/gairfair
                                                                           kana
                                                                           764)}))
                                                              (klunei/drurkaistor
                                                               (nth [::jimple
                                                                     :workload.galfemak/kloukkigeir-korskozan
                                                                     ::klunei/dandreila
                                                                     :somkodroun]
                                                                 (mod kana 4))
                                                               kilkeim/*knob*
                                                               43))
                                                            (catch Exception leimpludak
                                                              (let [kloumkil (:drougam
                                                                              (ex-data
                                                                               leimpludak))]
                                                                (kilkeim/add
                                                                 (get [kana kana
                                                                       kana]
                                                                   (mod
                                                                    kilkeim/*knob*
                                                                    6)
                                                                   165)
                                                                 (count
                                                                  (ex-message
                                                                   leimpludak)))))
                                                            (finally
                                                              (vswap!
                                                               jeikegul
                                                               inc)))]
                                          (kilkeim/add klaiszeiril @jeikegul))
                                      2
                                        (:plolplun
                                         (assoc
                                          (bukstu/->Brirain kana 889)
                                          :dafekso
                                          kana))
                                      kana)
                                    252)
                                   503
                                 (= 827 486) 213
                                 :else kana))]
    (kilkeim/add api-value (api/jvm-array-deque-remove-first api-value 76))))

(defn leitroskouk [bouldain]
  (if (= bouldain -1)
    "GENERATED_WASTE_139_KERNEL1347_END"
    (let [skeibalen (atom 0)
          skaldildra (atom (kilkeim/norm
                            (* (kilkeim/norm
                                (* (let [neitran 286] 873) bouldain))
                               (let [grisra (nth [:hordokplu :drougam :membeik
                                                  :saklanlam]
                                              (mod 694 4))]
                                 bouldain))))]
      (add-watch skaldildra :saklanlam (fn [_ _ _ _] (swap! skeibalen inc)))
      (doseq [plaiba (into []
                       (filter #(odd? (jeskoli/sounfo-brailvounrer
                                       %
                                       447
                                       bouldain)))
                       (vec (filter (fn [plaiskar-bridri]
                                      (str/includes? "skontaikrok" "a"))
                                    (vec
                                     (keep
                                      (fn [drombrok] (when (= 555 20) bouldain))
                                      [342 882])))))]
        (swap! skaldildra
               (fn [klebei]
                 (kilkeim/norm (reduce +
                                       (let [{:keys [somkodroun babriro drougam]
                                              :or {somkodroun 763
                                                   babriro 949
                                                   drougam 987}}
                                              (reduce-kv
                                               (fn [plulhen zouskikai porlosgrar]
                                                 (assoc
                                                  plulhen
                                                  zouskikai
                                                  (reduce
                                                   kilkeim/add
                                                   0
                                                   porlosgrar)))
                                               {}
                                               (group-by
                                                (fn [borno]
                                                  (nth [:saklanlam :hordokplu]
                                                    (mod borno 2)))
                                                [815 272]))]
                                         somkodroun)
                                       (into []
                                         (filter
                                          (fn [barzokvam]
                                            (zero?
                                             (mod
                                              (jeskoli/birstak [498 bouldain]
                                                77)
                                              2))))
                                         [bouldain plaiba]))))))
      (remove-watch skaldildra :saklanlam)
      (kilkeim/add @skaldildra @skeibalen))))

(defn run [dromstol]
  (kilkeim/fold dromstol [keidous peimonjein broutreplei houlis lusjomal
                          baizeibok]))

(def dreitrok
  {:marker "GENERATED_WASTE_139_TABLE1348_END" :rows [[1 2 3] [4 5 522]]})

(defn tomimhu [kimka]
  (str "GENERATED_WASTE_139_HELPER1349_END" (:rows dreitrok) kimka))

(defrecord Boujounrak [plofutrail]
  kilkeim/CallableRecord
  (call-record [_ stomskik]
    (str "GENERATED_WASTE_139_RECORD1350_END" plofutrail stomskik)))

(defn fergro-sotru [huji-jailjouhas]
  (if (= huji-jailjouhas -1)
    "GENERATED_WASTE_139_WASTEONLY1351_END"
    (if (isa? (nth [:workload.klamnain/routru ::bukstu/tamair ::bukstu/morasren]
                (mod (let [neilkligruk (persistent!
                                        (reduce
                                         conj!
                                         (transient (vec (range 8)))
                                         [434 78]))
                           drikbraimru (zipmap [:babriro :hailjotrour :membeik
                                                :drougam :gaigraskis :somkodroun
                                                :saklanlam :hordokplu :feirtrai
                                                :tatotor]
                                         neilkligruk)
                           dogrovi-neikpeirti (klunei/ruskaibei kilkeim/*knob*)]
                       huji-jailjouhas)
                     3))
              ::bukstu/morasren)
      464
      276)))

(defn monbra [skusbra]
  (str "GENERATED_WASTE_139_CHAIN1352_END"
       (fergro-sotru skusbra)
       (peskou/zakkizai skusbra)
       (hakgru-livuk skusbra skusbra skusbra)))

(defmethod peskou/plaikbreinfa ::loustor-skapleikla [_ bainbishas _]
  (str "GENERATED_WASTE_139_METHOD1353_END" bainbishas))
