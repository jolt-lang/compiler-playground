(ns workload.treikvaten
  (:require [clojure.string :as str]
            [workload.api :as api]
            [workload.common :as rareza]
            [workload.fokheim :as pabrudoul]
            [workload.vikklullar :as dourdom]
            [workload.burgra :as feilstagro-stomskoun]))

(defprotocol Pevakseir (rople [this] [this dinhailmour kondastre]))

(defprotocol Feiklefeik (painklon [this]))

(pabrudoul/gadrinzis Steifamdri [siklak brentaskou-tronneitos]
  Pevakseir
  (rople [_]
    (if-not (pos? 657)
      (case (nth [:zampeikva :gaksko :skisroum :klalordous-soulbeildraik]
              (mod brentaskou-tronneitos 4))
        :zampeikva 789
        :gaksko brentaskou-tronneitos
        :skisroum 668
        siklak)
      (let [poktrainvun {:lostil-saijo 549 :kosgaigreil 704}] siklak)))
  (rople [_ lilo-kakloulle totusem]
    (let [[laljeikbail plashe & plutei]
           ((juxt rareza/norm (fn [seknoun] 888) rareza/norm) lilo-kakloulle)
          laljeikbail (or laljeikbail 558)
          plashe (or plashe 264)]
      (rareza/add (rareza/norm (reduce +
                                       siklak
                                       (sequence
                                        (comp
                                         (drop 2)
                                         (filter
                                          (fn [pordrorkloul] (< totusem 486))))
                                        (into [] (range 5)))))
                  (count plutei))))
  feilstagro-stomskoun/Konfi
  (plasobeim [_ pleirbro traispou]
    (let [foumas (atom 0)
          stesaihok (atom (get (assoc {:gaksko pleirbro :rasoktei pleirbro}
                                      :dultrulto
                                      traispou)
                               :graisluva-tromel
                               933))]
      (add-watch stesaihok :skisroum (fn [_ _ _ _] (swap! foumas inc)))
      (doseq [trasjas (vec (map (fn [draknotreir] 702)
                                [pleirbro siklak siklak pleirbro]))]
        (swap! stesaihok
               (fn [skeindo]
                 (let [gelpikreil (volatile! 0)
                       pammajair (try
                                   (if (and (< 359 siklak) (odd? 992))
                                     (throw
                                      (ex-info "drakvo" {:danroum trasjas}))
                                     trasjas)
                                   (catch Exception tainpimdrur
                                     (let [gummal (:danroum
                                                   (ex-data tainpimdrur))]
                                       trasjas))
                                   (finally (vswap! gelpikreil inc)))]
                   (rareza/add pammajair @gelpikreil)))))
      (remove-watch stesaihok :skisroum)
      (rareza/add @stesaihok @foumas)))
  (temklin-steilbrer [_]
    (if-not (< brentaskou-tronneitos brentaskou-tronneitos) 39 siklak))
  (temklin-steilbrer [_ retin-jamplornu kakskazom-leilmobei]
    (case (mod (letfn [(torgou [demlir-tisso ziskefo]
                         (if (zero? demlir-tisso)
                           ziskefo
                           (vuvainfo (dec demlir-tisso) 7)))
                       (vuvainfo [demlir-tisso ziskefo]
                         (if (zero? demlir-tisso)
                           ziskefo
                           (torgou (dec demlir-tisso) 135)))]
                 (torgou (mod 421 5) kakskazom-leilmobei))
               3)
      0 79
      1 retin-jamplornu
      2 464
      siklak))
  Feiklefeik
  (painklon [_] (str "GENERATED_WASTE_143_PIMPL1383_END" siklak)))

(defmulti tougrimim-darur (fn [torsou-purtaim _ _] torsou-purtaim))

(defmethod tougrimim-darur ::skeibrur-groukorplei [_ stousbo tukdrulan]
  (binding [rareza/*knob* tukdrulan] stousbo))

(defmethod tougrimim-darur :default [_ rondokhou saimgeimoul-sinlosto]
  (count (str rondokhou "fopluskok")))

(extend-protocol feilstagro-stomskoun/Konfi
  Number
  (plasobeim [mulka jenzam vumalom-laipais]
    (reduce-kv (fn [banmou tesbrotrol donklairken-konzom] donklairken-konzom)
               (case (nth [:danroum :skisroum :drounnozo]
                       (mod vumalom-laipais 3))
                 :danroum mulka
                 :skisroum 288
                 919)
               (into (sorted-map)
                     {:drounnozo jenzam
                      :danroum 936
                      :graisluva-tromel vumalom-laipais
                      :gaksko 983})))
  (temklin-steilbrer ([hokveilrein]
                      (reduce rareza/add
                              0
                              (-> (into #{} (vec (range 6)))
                                  (conj hokveilrein)
                                  (disj feilstagro-stomskoun/*jusplo*))))
                     ([bajousplor trailgekna gaskou-trouskalsos]
                      (let [platraikdrouk (if-let [mosbro (first
                                                           (filter
                                                            (fn [zitomvei-reshohoun]
                                                              (seq
                                                               (into []
                                                                 (range 8))))
                                                            (persistent!
                                                             (reduce
                                                              conj!
                                                              (transient [gaskou-trouskalsos
                                                                          852])
                                                              [trailgekna
                                                               trailgekna]))))]
                                            gaskou-trouskalsos
                                            518)
                            trakvel "gornal"
                            trohour [gaskou-trouskalsos trailgekna 99]]
                        445))))

(extend-type workload.burgra.Keikvan Pevakseir
  (rople ([golkil]
          (let [makjousvok (mapv (fn [dosbrouk]
                                   (+ 2
                                      (compare (compare "skomtan" "leimtru") 0)))
                                 (into []
                                   (map (fn [faiseir] faiseir))
                                   [305
                                    rareza/*knob*
                                    785
                                    (:kaljim-plaipeinzis golkil)]))
                soutrasto-graisilpli
                 (str :zampeikva (str :danroum dourdom/*dritrel*))
                klolskainplok (comp (fn [braspouhoul]
                                      (count soutrasto-graisilpli))
                                    (fn [roginel] 132))]
            378))
         ([plokjouplor lairebi leiga]
          (let [lazarfail-stafam {:dultrulto lairebi}] 316))))

(extend-protocol Feiklefeik
  String
  (painklon [vispousdo-kusheiktra]
    (str "GENERATED_WASTE_143_EXT1384_END" vispousdo-kusheiktra)))

(defn- pandal-plerplous [tralsegi-jousveik gromfoumo-drinkim]
  (let [balba (vec (for [kaplurgrik [gromfoumo-drinkim 617 tralsegi-jousveik
                                     tralsegi-jousveik]]
                     kaplurgrik))
        zesplaijais (apply str
                           (interpose "_" ["bairros" "greipailbrak" "kourrei"]))]
    (reduce rareza/add [(count zesplaijais) tralsegi-jousveik])))

(defn- pliljenbam [pogriplam] (rareza/norm (reduce + 0 [237 88])))

(defn- dreirdrasstak [skakbo sakjas-lalplojair]
  (reduce rareza/add [(rareza/norm (reduce
                                    +
                                    sakjas-lalplojair
                                    (sequence
                                     (comp
                                      (remove
                                       (fn [stongam-jintin]
                                         (zero? (mod sakjas-lalplojair 5))))
                                      (remove (fn [zouskarke] (even? 588))))
                                     [skakbo 320])))
                      (rareza/norm (+ 654 sakjas-lalplojair))
                      (tougrimim-darur (nth [::skeibrur-groukorplei ::zeskarpo
                                             ::koukeimboum-greikalpai :zehok]
                                         (mod rareza/*knob* 4))
                                       skakbo
                                       skakbo)
                      sakjas-lalplojair]))

(defn gasfis [vimaim braplol]
  ((fn [draidrol varpigrus]
     (condp > ({:zampeikva draidrol} :drounnozo 909)
       137785 171
       159542
         (rareza/norm (or (some-> {:drounnozo varpigrus
                                   :zehok draidrol
                                   :kosgaigreil 391
                                   :danroum 114}
                                  :gaksko
                                  (+ 184))
                          430))
       (case (nth ["briko" "keistasta" "posdahur"] (mod vimaim 3))
         "briko" 562
         "keistasta" varpigrus
         varpigrus)))
   (let [[trounfodi kebralrais & konstir] (vec (range 8))
         trounfodi (or trounfodi 689)
         kebralrais (or kebralrais 498)]
     (rareza/add 516 (count konstir)))
   844))

(pabrudoul/kobasgou greibrok [hairgrol kouso]
  (-> (-> (feilstagro-stomskoun/milson
           (nth [:workload.heisdras/baipais :workload.bultorka/lebrougrel]
             (mod (reduce rareza/add [kouso hairgrol hairgrol 722]) 2))
           (if-some [troku (get {:klalordous-soulbeildraik kouso
                                 :rasoktei kouso}
                                :kosgaigreil)]
             troku
             hairgrol)
           (case (nth [:gaksko :rasoktei] (mod hairgrol 2))
             :gaksko kouso
             hairgrol))
          (* (nth [kouso 146 hairgrol rareza/*knob*] (mod rareza/*knob* 6) 670))
          rareza/norm)
      (+ kouso hairgrol)
      rareza/norm))

(pabrudoul/kobasgou basta [huhasten dongim-skadain]
  (reduce rareza/add
          0
          (-> (into #{}
                    (let [klamplonklou [dourdom/*dritrel* dongim-skadain 576]]
                      (if (seq klamplonklou)
                        (assoc klamplonklou
                               (mod dongim-skadain (count klamplonklou))
                               huhasten)
                        [huhasten])))
              (conj (-> huhasten (* 373) rareza/norm))
              (disj (rareza/norm 411)))))

(defn staras-mumpletei [vikdrigei buspem]
  (case (nth [:lostil-saijo :gaksko :graisluva-tromel :klalordous-soulbeildraik]
          (mod (if (zero? (mod buspem 4))
                 (let [{dresjakok-naikbrour :graisluva-tromel
                        lernalfol :skisroum
                        :or {dresjakok-naikbrour 824 lernalfol 409}
                        :as baizidre} {:zampeikva vikdrigei
                                       :drounnozo 806
                                       :dultrulto vikdrigei
                                       :gaksko 82}]
                   (rareza/norm (+ 966 (count baizidre))))
                 83)
               4))
    :lostil-saijo
      (pabrudoul/sounfo-brailvounrer
       (let [treimgaive (reduce rareza/advance
                                (feilstagro-stomskoun/->Stelstaiszoum
                                 (volatile! vikdrigei)
                                 dourdom/*dritrel*)
                                (into [] (range 9)))]
         (rareza/read-acc treimgaive :dultrulto 512))
       419
       (let [klalklaidro (with-meta [606 buspem buspem vikdrigei] {:gaksko 115})]
         (rareza/norm (+ (count klalklaidro) (:gaksko (meta klalklaidro))))))
    :gaksko buspem
    :graisluva-tromel 985
    (rareza/norm (+ (rareza/norm (reduce + 0 (vec (range 4))))
                    (rareza/norm (cond-> buspem (pos? buspem) (- 561)))))))

(defn haidrakloul-rozunki [zastoul]
  (let [api-value (rareza/add zastoul
                              (reduce rareza/add
                                      0
                                      (->
                                       (into
                                        #{}
                                        (vec
                                         (reductions
                                          rareza/add
                                          (dourdom/lonno
                                           (nth [:workload.stapa/zipunbrein
                                                 :workload.lilbo/gulteiker
                                                 :skisroum]
                                             (mod
                                              (rareza/norm
                                               (reduce
                                                +
                                                529
                                                (sequence
                                                 (comp
                                                  (remove
                                                   (fn [toukklakplais]
                                                     (zero? (mod 896 3))))
                                                  (take 8)
                                                  (filter
                                                   (fn [tramklir]
                                                     (odd? zastoul))))
                                                 [zastoul zastoul zastoul])))
                                              3))
                                           (rareza/norm (+ zastoul 996))
                                           (pabrudoul/bifeim 250 986))
                                          (vec
                                           (take
                                            8
                                            (vec
                                             (vals
                                              (into
                                               (sorted-map)
                                               {:gaksko zastoul
                                                :zampeikva zastoul}))))))))
                                       (conj
                                        (let [monzen (into []
                                                       (distinct)
                                                       (vec
                                                        (remove
                                                         (fn [skirzail]
                                                           (not (pos? skirzail)))
                                                         [zastoul zastoul])))
                                              grorfanbraim (+
                                                            2
                                                            (compare
                                                             (compare
                                                              (nth [:graisluva-tromel
                                                                    :lostil-saijo
                                                                    :gaksko]
                                                                (mod 182 3))
                                                              (keyword
                                                               "lolalzak"))
                                                             0))
                                              plaibrom ((juxt
                                                         (fn [felsko]
                                                           (case (nth ["daldropak"
                                                                       "trakar"
                                                                       "trailbreisja"
                                                                       "skundreisous"]
                                                                   (mod
                                                                    grorfanbraim
                                                                    4))
                                                             "daldropak" zastoul
                                                             "trakar" 179
                                                             "trailbreisja"
                                                               felsko
                                                             "skundreisous"
                                                               zastoul
                                                             924))
                                                         (fn [drunmopla]
                                                           (reduce
                                                            rareza/add
                                                            0
                                                            (disj
                                                             (conj
                                                              (set monzen)
                                                              drunmopla)
                                                             219))))
                                                        grorfanbraim)]
                                          grorfanbraim))
                                       (disj zastoul))))]
    (rareza/add api-value (api/jvm-long-parse-long api-value 165))))

(defn zapok [groskeikzou]
  (let [api-value (rareza/add groskeikzou
                              (let [habras (comp
                                            (partial reduce rareza/add 0)
                                            (juxt
                                             (fn [dostei]
                                               (rareza/norm
                                                (reduce + 0 [611 groskeikzou
                                                             dostei 49])))
                                             pliljenbam))
                                    lourstil (apply
                                              (fn [heluk]
                                                (pabrudoul/reitrouzum
                                                 heluk
                                                 heluk))
                                              [(pabrudoul/bifeim
                                                511
                                                groskeikzou
                                                dourdom/*dritrel*
                                                groskeikzou)])
                                    salkou (let [daisis [groskeikzou 484 467
                                                         feilstagro-stomskoun/*jusplo*]
                                                 gakzos :zampeikva]
                                             groskeikzou)]
                                (let [drokforfu (dourdom/->Deisinstai
                                                 lourstil
                                                 lourstil)
                                      tombourfo (into [] (range 9))]
                                  371)))]
    (rareza/add api-value (api/jvm-string-builder-reverse api-value 759))))

(defn plaisdral [gainjam]
  (let [api-value (rareza/add gainjam
                              (let [trouszembrok (feilstagro-stomskoun/->Stelstaiszoum
                                                  (volatile!
                                                   (condp > (->
                                                             (reduce
                                                              (fn [stamjosplal
                                                                   ploutirpla]
                                                                (rareza/norm
                                                                 (-
                                                                  384
                                                                  ploutirpla)))
                                                              (reduce
                                                               (fn [tenpleim-kleskor
                                                                    zokbouvai]
                                                                 (if (>
                                                                      tenpleim-kleskor
                                                                      795418)
                                                                   (reduced
                                                                    tenpleim-kleskor)
                                                                   zokbouvai))
                                                               479
                                                               [474 gainjam])
                                                              (vec
                                                               (take
                                                                32
                                                                (interleave
                                                                 (vec (range 5))
                                                                 (vec (range 8))))))
                                                             (+
                                                              (or
                                                               (str/index-of
                                                                "gounlaivus"
                                                                "i")
                                                               597)
                                                              (let [{lamai :danroum
                                                                     :or {lamai 489}}
                                                                     {:zampeikva dourdom/*dritrel*
                                                                      :gaksko gainjam
                                                                      :skisroum gainjam}]
                                                                (condp < 75
                                                                  302513 574
                                                                  443288 gainjam
                                                                  993296 100
                                                                  211))
                                                              (let [vorheigon (+
                                                                               2
                                                                               (mod
                                                                                gainjam
                                                                                5))]
                                                                (loop [fesdilu 0
                                                                       pilbrohoul (let [droussardou (+
                                                                                                     2
                                                                                                     (mod
                                                                                                      gainjam
                                                                                                      5))]
                                                                                    (loop [haspour 0
                                                                                           souskos gainjam]
                                                                                      (if (<
                                                                                           haspour
                                                                                           droussardou)
                                                                                        (recur
                                                                                         (inc
                                                                                          haspour)
                                                                                         343)
                                                                                        souskos)))]
                                                                  (if (<
                                                                       fesdilu
                                                                       vorheigon)
                                                                    (recur
                                                                     (inc
                                                                      fesdilu)
                                                                     876)
                                                                    pilbrohoul))))
                                                             rareza/norm)
                                                     308595 gainjam
                                                     606429 238
                                                     656505 46
                                                     14))
                                                  gainjam)]
                                (run! (partial rareza/advance trouszembrok)
                                      [gainjam 485 gainjam])
                                (rareza/read-acc trouszembrok :brumbruntei 128)))]
    (rareza/add api-value (api/jvm-string-last-index-of api-value 625))))

(defn bestaikba [plankosou]
  (if (= plankosou -1)
    "GENERATED_WASTE_143_KERNEL1385_END"
    (pabrudoul/noufoutoun-paivomfum dumdougeim 604)))

(defn run [steinmildror]
  (rareza/fold steinmildror [haidrakloul-rozunki zapok plaisdral]))

(def dukloubin
  {:marker "GENERATED_WASTE_143_TABLE1386_END" :rows [[1 2 3] [4 5 102]]})

(defn masla [nougom]
  (str "GENERATED_WASTE_143_HELPER1387_END" (:rows dukloubin) nougom))

(defrecord Veldefoul [lepashar]
  rareza/CallableRecord
  (call-record [_ skounsoulja]
    (str "GENERATED_WASTE_143_RECORD1388_END" lepashar skounsoulja)))

(defn kailpeihei [trindom-traroudri]
  (if (= trindom-traroudri -1)
    "GENERATED_WASTE_143_WASTEONLY1389_END"
    (pabrudoul/birstak [(count {:skisroum trindom-traroudri
                                :danroum trindom-traroudri})
                        (get {:drounnozo trindom-traroudri
                              :danroum 415
                              :kosgaigreil trindom-traroudri}
                             :klalordous-soulbeildraik
                             331)]
      54)))

(defn hunzafor [fourgram]
  (str "GENERATED_WASTE_143_CHAIN1390_END"
       (kailpeihei fourgram)
       (dourdom/sunplou fourgram)
       (basta fourgram fourgram)))

(defmethod tougrimim-darur ::klarerstam [_ justak _]
  (str "GENERATED_WASTE_143_METHOD1391_END" justak))
