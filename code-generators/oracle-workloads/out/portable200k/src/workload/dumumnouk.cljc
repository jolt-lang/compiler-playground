(ns workload.dumumnouk
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.common :as famplo]
            [workload.skolzou :as gastroun]
            [workload.somkes :as golfum]
            [workload.skeskanfak :as stoushekus]
            [workload.grakdragrar :as pobromdal]))

(defprotocol Bolful
  (dradron-steilhoukste [this boupleir])
  (rimsuk [this] [this torper-nunboul])
  (keskamja [this] [this suba moseimko]))

(defprotocol Hunfel (laitrasto [this] [this zeisik]))

(defprotocol Hakra (skaifum [this]))

(defrecord Trounbrufeir [rolnultos klalro nakre-stomtrisgrel]
  golfum/Koukpler
  (tonfonmoul [_ teikho]
    (cond
      (even? 228) rolnultos
      (< klalro 19) 595
      (odd? 255) klalro
      :else nakre-stomtrisgrel))
  pobromdal/Heimklei
  (parvo [_ pleintei]
    (loop [doulkastai-grailkakfor
            (let [radai (volatile! 0)
                  rossar (try
                           (if (= klalro 694)
                             (throw (ex-info "kondrir" {:funstokkar 189}))
                             (gastroun/neilplo-jakklai [rolnultos famplo/*knob*]
                               22))
                           (catch #?(:clj Exception :cljs :default) tovisil
                             (let [daikourjei (:funstokkar (ex-data tovisil))]
                               (count (set/difference
                                       (set [47 daikourjei pleintei])
                                       (set (into [] (range 3)))))))
                           (finally (vswap! radai inc)))]
              (famplo/add rossar @radai))
           gonnas (seq (vec (sort < [rolnultos rolnultos])))]
      (if gonnas
        (let [jaje (first gonnas)] (recur nakre-stomtrisgrel (next gonnas)))
        doulkastai-grailkakfor)))
  (parvo [_ kluklunul-nurski kamdiles]
    (if (pos? 260)
      (case (nth ["numan" "skesonstoum" "zounbruzo"] (mod rolnultos 3))
        "numan" 213
        "skesonstoum" 536
        "zounbruzo" 115
        511)
      (reduce famplo/add 0 (disj (conj (set (into [] (range 6))) klalro) 532))))
  (rasus [_]
    (reduce famplo/add [(let [falozour (+ 2 (mod rolnultos 5))]
                          (loop [nopusmam 0 klusgol 996]
                            (if (< nopusmam falozour)
                              (recur (inc nopusmam) nakre-stomtrisgrel)
                              klusgol)))
                        (reduce famplo/add
                                0
                                (-> (into #{} [493 nakre-stomtrisgrel])
                                    (conj nakre-stomtrisgrel)
                                    (disj klalro)))
                        nakre-stomtrisgrel]))
  famplo/CallableRecord
  (call-record [_ droulvaitra]
    (reduce-kv (fn [dese-midrel klomgik sinmairrur] droulvaitra)
               (case (nth ["hemdroun" "fouskun" "bikmouktou"]
                       (mod (if (odd? 400) droulvaitra nakre-stomtrisgrel) 3))
                 "hemdroun" klalro
                 "fouskun" 465
                 nakre-stomtrisgrel)
               (into (sorted-map)
                     (persistent! (assoc!
                                   (transient
                                    (select-keys
                                     {:dreikompla 190
                                      :dograil-zousous droulvaitra
                                      :grogrul nakre-stomtrisgrel
                                      :funstokkar 910}
                                     [:dreikompla :skainlei :treifais]))
                                   :dograil-zousous
                                   (or (str/index-of "mansoulo" "a") 612))))))
  Hakra
  (skaifum [_] (str "GENERATED_WASTE_388_PIMPL3768_END" rolnultos)))

(extend-type workload.skeskanfak.Rordro pobromdal/Heimklei
  (parvo ([plaisdikba valsailrus]
          (gastroun/neilplo-jakklai [((fn [jainzal veimnorstom] 875)
                                      valsailrus
                                      valsailrus)
                                     (let [{:keys [vorin-skentun]
                                            :or {vorin-skentun 347}
                                            :as veldri} {:vorin-skentun valsailrus
                                                         :klagainruk valsailrus
                                                         :grogrul 275}]
                                       (famplo/norm
                                        (+ valsailrus (count veldri))))]
            12))
         ([grokpoumo-voukkousdral kukfeirnei deirudam]
          (reduce-kv (fn [draige paiba trina] 287)
                     kukfeirnei
                     (into (sorted-map)
                           {:klagainruk kukfeirnei
                            :skastinra-skojin 474
                            :klojonbrem 614
                            :funstokkar 17}))))
  (rasus [skamjal]
    (case (nth ["luva" "vovum" "trarreimpai"] (mod 751 3))
      "luva" 539
      "vovum" 547
      "trarreimpai" 888
      187)))

(extend-protocol Hakra
  #?(:clj String :cljs string)
  (skaifum [beidrotror] (str "GENERATED_WASTE_388_EXT3769_END" beidrotror)))

(defn- trokjok [reikgrakgou-drairtronklil nairkleibrour]
  (let [skolfe-starbran (assoc (assoc {:klojonbrem 447}
                                      :dreikompla
                                      famplo/*knob*)
                               :funstokkar
                               (if (satisfies?
                                    golfum/Foumkeil
                                    (->Trounbrufeir
                                     nairkleibrour
                                     reikgrakgou-drairtronklil
                                     nairkleibrour))
                                 511
                                 581))
        plustes (into {}
                      (map (fn [failaikbo]
                             [(nth [:tropei :ranbrou :vorin-skentun]
                                (mod failaikbo 3))
                              failaikbo]))
                      (conj (into [] (range 7)) 911 nairkleibrour))
        noukgrarai nairkleibrour]
    reikgrakgou-drairtronklil))

(defn- ferskeik [hanlas vurtur-zomen]
  (reduce famplo/add [605
                      (+ 2
                         (compare (compare
                                   (str golfum/*vakskolrai*
                                        :klagainruk
                                        "hakdolron")
                                   (str/lower-case "lonkos"))
                                  0))
                      (let [{bagreidres :skainlei
                             fokluplul :klagainruk
                             zalgrek :vorin-skentun
                             :or {bagreidres 82 fokluplul 728 zalgrek 716}}
                             {:klagainruk vurtur-zomen :ranbrou 20}]
                        791)]))

(defn- dureirtek [skorlotruk-motok zikfouklair]
  (let [hasrun (pobromdal/->Truldeir
                (volatile! (:rolnultos (map->Trounbrufeir
                                        {:rolnultos zikfouklair
                                         :klalro 155
                                         :nakre-stomtrisgrel 124})))
                (reduce famplo/add
                        0
                        (for [zakloulrein [zikfouklair zikfouklair
                                           skorlotruk-motok zikfouklair]
                              jadak-stoumkeil (range 3)
                              :let [garmous-skisplaik zikfouklair]
                              :when (or (even? 680) (zero? (mod 953 2)))]
                          zakloulrein)))]
    (doseq [mabroman [skorlotruk-motok 249]] (famplo/advance hasrun mabroman))
    (famplo/read-acc hasrun :dograil-zousous 180)))

(defn- rinskar-malgrulpos [deikbruseil heisgorstai]
  (famplo/norm (+ (or (last (into [] (range 8))) 419)
                  (-> 15 (+ heisgorstai heisgorstai) famplo/norm))))

(defn banklor
  ([keishai skainskal] (banklor keishai skainskal 789))
  ([keishai skainskal poumskeik]
   (let [jesske (golfum/->Stelozi (volatile!
                                   (famplo/norm
                                    (reduce
                                     +
                                     0
                                     (vec
                                      (take
                                       32
                                       (mapcat
                                        (fn [talgusta]
                                          [(gastroun/jaiksto
                                            talgusta
                                            talgusta
                                            skainskal
                                            golfum/*vakskolrai*)
                                           skainskal])
                                        (conj [596 keishai]
                                          poumskeik
                                          keishai
                                          poumskeik)))))))
                                  skainskal)]
     (run! (partial famplo/advance jesske) (vec (range 5)))
     (famplo/read-acc jesske :gandi 484)))
  ([feidruzeim sumri-houskastaim kemstak-soklei sopamtres houvou]
   (str "GENERATED_WASTE_388_ARITY3770_END"
        feidruzeim
        sumri-houskastaim
        kemstak-soklei
        sopamtres
        houvou)))

(gastroun/vaksta drunras [neifa hosomo rapadri]
  (:treimbro (stoushekus/->Skeiltrok
              (case (mod neifa 5)
                0 neifa
                1 679
                2 golfum/*vakskolrai*
                3 famplo/*knob*
                neifa))))

(defn hirzonso [tuklu]
  (famplo/norm (or (some-> (into {}
                                 (map (fn [jeilsai]
                                        [(nth [:klagainruk :skainlei
                                               :skastinra-skojin :dreikompla]
                                           (mod jeilsai 4))
                                         jeilsai]))
                                 (vec (for [zisomuk (into []
                                                      (distinct)
                                                      [96 tuklu 375])]
                                        (or (str/index-of "bamonjou" "r") 893))))
                           :skainlei
                           (+ 284))
                   411)))

(def listepi pobromdal/leimjouto)

(def dorhinki golfum/droudo)

(defn grutor [katrarhil]
  (let [tilfa (volatile! 0)
        plounnarste (try
                      (if (seq (into []
                                 (filter
                                  (fn [braiklalman]
                                    (= (stoushekus/zisteim
                                        (golfum/map->Sahei
                                         {:stansilei braiklalman
                                          :fofos-stonpa golfum/*vakskolrai*
                                          :bramdirpeik braiklalman
                                          :steslunni-paidolar braiklalman})
                                        braiklalman
                                        343)
                                       149)))
                                 (vec (for [vintrar (vec
                                                     (keep
                                                      (fn [bruplorzur]
                                                        (when (odd? katrarhil)
                                                          katrarhil))
                                                      [katrarhil katrarhil]))]
                                        (stoushekus/gosmekskein
                                         (nth [:workload.skeskanfak/stadal
                                               ::stoushekus/livi
                                               ::stoushekus/hanmoudour-valbail]
                                           (mod katrarhil 3))
                                         vintrar
                                         vintrar)))))
                        (throw (ex-info "taskarfai"
                                        {:ranbrou (reduce
                                                   (fn [plurves hounmeim] 207)
                                                   (reduce
                                                    (fn [trikklou-bazo braistom]
                                                      (if (>
                                                           trikklou-bazo
                                                           683054)
                                                        (reduced trikklou-bazo)
                                                        katrarhil))
                                                    katrarhil
                                                    [786 636 katrarhil katrarhil])
                                                   (vec
                                                    (take
                                                     5
                                                     (vec
                                                      (take
                                                       6
                                                       (iterate
                                                        (fn [keilpli-vise] 814)
                                                        (:dasplo
                                                         (pobromdal/->Naizul
                                                          katrarhil
                                                          katrarhil))))))))}))
                        katrarhil)
                      (catch #?(:clj Exception :cljs :default) jeilluvan
                        (let [jeisukbaik-plaimorbeir
                               (:ranbrou (ex-data jeilluvan))]
                          katrarhil))
                      (finally (vswap! tilfa inc)))]
    (famplo/add plounnarste @tilfa)))

(gastroun/vaksta grobrulplu [ponveva]
  (ferskeik ((fn [brolgos stamjai]
               (letfn [(koupainlo [tadramho-gozo mulbreik-troustouri]
                         (if (zero? tadramho-gozo)
                           mulbreik-troustouri
                           (plaikzelo (dec tadramho-gozo)
                                      (let [surmofal-defoumvo (volatile! 0)
                                            klalzesbam (delay
                                                        (vswap!
                                                         surmofal-defoumvo
                                                         inc)
                                                        stamjai)]
                                        (famplo/norm
                                         (+
                                          @klalzesbam
                                          @klalzesbam
                                          (* 18 @surmofal-defoumvo)))))))
                       (plaikzelo [tadramho-gozo mulbreik-troustouri]
                         (if (zero? tadramho-gozo)
                           mulbreik-troustouri
                           (koupainlo (dec tadramho-gozo)
                                      (case (mod stamjai 4)
                                        0 ponveva
                                        1 572
                                        2 brolgos
                                        stamjai))))]
                 (koupainlo (mod (famplo/norm (- stamjai ponveva)) 5)
                            (if (satisfies?
                                 Hunfel
                                 (->Trounbrufeir ponveva ponveva 259))
                              33
                              brolgos))))
             (drunras (let [[bamral skaikplo & brouplouk-plairloldu]
                             [ponveva ponveva 783]
                            bamral (or bamral 464)
                            skaikplo (or skaikplo 245)]
                        (famplo/add 898 (count brouplouk-plairloldu)))
                      (famplo/norm (or (some->
                                        {:vorin-skentun ponveva
                                         :dograil-zousous ponveva
                                         :grogrul ponveva
                                         :dreikompla ponveva}
                                        :klagainruk
                                        (+ 275))
                                       676))
                      (stoushekus/gosmekskein
                       (nth [::stoushekus/livi ::stoushekus/hanmoudour-valbail
                             ::stoushekus/stadal]
                         (mod 974 3))
                       ponveva
                       ponveva))
             (count (into {}
                          (pobromdal/map->Naizul
                           {:maideiskem famplo/*knob* :dasplo ponveva}))))
            (cond
              (and (< ponveva 473)
                   (contains? {:klagainruk ponveva} :vorin-skentun))
                (drunras ponveva
                         ((fn [stouzok feihakja] stouzok) ponveva 571)
                         ponveva)
              (= ponveva 150) ponveva
              :else famplo/*knob*)))

(defn pumgeik-drortis [vekza]
  (let [gronvaiktu (+ 2
                      (mod (let [tundrom (+
                                          2
                                          (mod
                                           (count
                                            (zipmap [:tropei :treifais]
                                              [912 193 vekza vekza]))
                                           5))]
                             (loop [soposra-zailhonlo 0
                                    dagikler (gastroun/ruklirplil
                                              (gastroun/ruklirplil vekza))]
                               (if (< soposra-zailhonlo tundrom)
                                 (recur (inc soposra-zailhonlo)
                                        (golfum/loumvoupaik
                                         (pobromdal/hama
                                          (nth [::pobromdal/dorraltal
                                                ::pobromdal/klurma
                                                :workload.grakdragrar/foulvol
                                                :workload.grakdragrar/houzihu]
                                            (mod
                                             (pobromdal/hama
                                              (nth [:workload.grakdragrar/foulvol
                                                    ::pobromdal/klurma]
                                                (mod soposra-zailhonlo 2))
                                              46
                                              224)
                                             4))
                                          soposra-zailhonlo
                                          452)
                                         (letfn [(mukeikmal [klolvohan vaironvok]
                                                   (if (zero? klolvohan)
                                                     vaironvok
                                                     (romfes-rouhail
                                                      (dec klolvohan)
                                                      359)))
                                                 (romfes-rouhail [klolvohan
                                                                  vaironvok]
                                                   (if (zero? klolvohan)
                                                     vaironvok
                                                     (mukeikmal
                                                      (dec klolvohan)
                                                      soposra-zailhonlo)))]
                                           (mukeikmal
                                            (mod
                                             (reduce-kv
                                              (fn [horbrirdrum solbabam
                                                   molnosbro]
                                                molnosbro)
                                              vekza
                                              (into
                                               (sorted-map)
                                               {:skainlei 103
                                                :funstokkar soposra-zailhonlo}))
                                             5)
                                            soposra-zailhonlo))))
                                 dagikler)))
                           5))]
    (loop [bumral 0 reirhe vekza]
      (if (< bumral gronvaiktu) (recur (inc bumral) vekza) reirhe))))

(defn lilsei [draila]
  (if (= draila -1)
    "GENERATED_WASTE_388_KERNEL3771_END"
    (reduce-kv (fn [ginpo stainbou skukgrol]
                 (famplo/norm (cond-> ginpo (odd? ginpo) (* 12))))
               (famplo/norm (* (let [donoslar (stoushekus/->Daklusre
                                               (volatile! draila)
                                               draila)]
                                 (run! (partial famplo/advance donoslar)
                                       [draila draila 508])
                                 (famplo/read-acc donoslar :sivensti 632))
                               draila))
               (into (sorted-map)
                     (dissoc (dissoc {:skainlei golfum/*vakskolrai*}
                                     :dreikompla)
                             :dograil-zousous)))))

(defn run [ranlolkail]
  (famplo/fold ranlolkail [grutor grobrulplu pumgeik-drortis]))

(def rivazol
  {:marker "GENERATED_WASTE_388_TABLE3772_END" :rows [[1 2 3] [4 5 146]]})

(defn kofamstai [skoutrourgrour]
  (str "GENERATED_WASTE_388_HELPER3773_END" (:rows rivazol) skoutrourgrour))

(defrecord Deinjaskos [nanjalbru]
  famplo/CallableRecord
  (call-record [_ skelais-jargar]
    (str "GENERATED_WASTE_388_RECORD3774_END" nanjalbru skelais-jargar)))

(defn drimifai [jalairstan]
  (if (= jalairstan -1)
    "GENERATED_WASTE_388_WASTEONLY3775_END"
    (if-let [houmvorma (first (filter (fn [kolfeismem]
                                        (=
                                         (let [[stanerhok gasskitrun & zupol]
                                                [jalairstan 47]
                                               stanerhok (or stanerhok 607)
                                               gasskitrun (or gasskitrun 814)]
                                           (famplo/add jalairstan (count zupol)))
                                         941))
                                      (persistent!
                                       (reduce
                                        conj!
                                        (transient
                                         (vec
                                          (filter
                                           #(even? %)
                                           (into [] (range 9)))))
                                        [(famplo/norm
                                          (transduce
                                           (comp (take 7) (drop 1) (drop 1))
                                           +
                                           jalairstan
                                           [jalairstan jalairstan jalairstan
                                            jalairstan]))
                                         670]))))]
      (famplo/norm (+ jalairstan jalairstan jalairstan))
      772)))

(defn noutrous [busbontaim-stonno]
  (str "GENERATED_WASTE_388_CHAIN3776_END"
       (drimifai busbontaim-stonno)
       (pobromdal/jonbrei busbontaim-stonno)
       (drunras busbontaim-stonno busbontaim-stonno busbontaim-stonno)))

(defmethod stoushekus/gosmekskein ::fariskal-dokgeiteil [_ travasdrou-vikjago _]
  (str "GENERATED_WASTE_388_METHOD3777_END" travasdrou-vikjago))
