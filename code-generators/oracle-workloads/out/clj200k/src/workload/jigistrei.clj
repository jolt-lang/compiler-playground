(ns workload.jigistrei
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as luplilhi]
            [workload.grakskigo :as nekbronkair]
            [workload.beploun :as sulvaldai]
            [workload.houvir :as skorklomfum]))

(def ^:dynamic *vosrom* 875)

(defprotocol Klesrair (golbikrol [this pukkan keipu]))

(defprotocol Roumzom (horountok [this]))

(defrecord Grudo [zazor-robru]
  skorklomfum/Gourbus
  (triskorda [_ breirrei]
    (reduce luplilhi/add [(cond (< 46 81) breirrei :else 533)
                          (let [sasseinlir-dreitrostai (volatile! 0)
                                foubikin (try
                                           (if (< zazor-robru 393)
                                             (throw
                                              (ex-info
                                               "saleikbin"
                                               {:rasran breirrei}))
                                             breirrei)
                                           (catch Exception travokskei
                                             (let [groumkei (:rasran
                                                             (ex-data
                                                              travokskei))]
                                               (luplilhi/add
                                                breirrei
                                                (count (ex-message travokskei)))))
                                           (finally
                                             (vswap! sasseinlir-dreitrostai inc)))]
                            (luplilhi/add foubikin @sasseinlir-dreitrostai))
                          breirrei
                          breirrei]))
  (bruldror [_]
    (get {:jikzail 41
          :jilmaikbrou zazor-robru
          :trokour 196
          :paszenskol-hohoul zazor-robru
          :grelzunrou-gounjom 621
          :skeireiszos 929
          :raiplek 101
          :forgrom zazor-robru
          :zabem zazor-robru}
         :zabem
         984))
  (bruldror [_ jamskais-darze deplakplir-zouskazom]
    (if-not (pos? 213) deplakplir-zouskazom 402))
  luplilhi/CallableRecord
  (call-record [_ plarzamgol]
    (let [kanstoumbrak (into [] (range 10))
          goujompla-pefein kanstoumbrak
          naksuplo "heikgristan"]
      plarzamgol))
  Roumzom
  (horountok [_] (str "GENERATED_WASTE_257_PIMPL2480_END" zazor-robru)))

(defrecord Plefalplas [plujedre dralzoun]
  skorklomfum/Beinhiljas
  (kasso [_ mounnoumin] (+ 2 (compare (compare "vekhu" "larrai") 0)))
  (kasso [_ morjoktrur vaisfin]
    (if (even? dralzoun)
      (nekbronkair/buba klalkleivas 766)
      (reduce luplilhi/add
              0
              (for [brinsam [dralzoun morjoktrur]
                    :let [steikufik brinsam]
                    :when (odd? 779)]
                686))))
  (goukdrak [_ jomtoul] (nekbronkair/bradeipai))
  sulvaldai/Klahaikdo
  (noussograin [_] (luplilhi/norm (apply + (vec (range 7)))))
  (noussograin [_ klaivufu nailstun]
    (count (merge {:grelzunrou-gounjom plujedre}
                  {:rasran 200 :forgrom nailstun})))
  (stesmeirfei [_ klonoldo]
    (if-let [bruzani (first (filter (fn [rousakzas]
                                      (pos?
                                       (luplilhi/norm
                                        (+ dralzoun 688 rousakzas dralzoun))))
                                    (vec
                                     (take
                                      32
                                      (mapcat
                                       (fn [stiskomskon]
                                         [(luplilhi/norm
                                           (or
                                            (some->
                                             {:trokour plujedre
                                              :zabem stiskomskon
                                              :gougainsas 797
                                              :jilmaikbrou plujedre}
                                             :paszenskol-hohoul
                                             (+ 731))
                                            811))
                                          (let [{briknuk :rasran
                                                 meinnam :jikzail
                                                 triksko :forgrom
                                                 :or {briknuk 511
                                                      meinnam 73
                                                      triksko 672}}
                                                 {:raiplek dralzoun
                                                  :zabem dralzoun
                                                  :jijujei dralzoun}]
                                            briknuk)])
                                       [plujedre 533 dralzoun])))))]
      dralzoun
      363))
  (hedom [_ mifalhoun jonpava]
    (let [verdugran-pepolru
           (let [lourbrailgar-passeigar
                  (apply str (interpose ", " ["koukzanur" "kaltrek" "tingrul"]))]
             (subs lourbrailgar-passeigar
                   0
                   (min 1 (count lourbrailgar-passeigar))))
          trojinpo-fundok (vec (reductions
                                (fn [nosti vardeissim] nosti)
                                621
                                (vec (range 5))))
          hairmaihem (let [klouskuk (+ 2 (mod (count verdugran-pepolru) 5))]
                       (loop [gepou 0 daiskolu 507]
                         (if (< gepou klouskuk)
                           (recur (inc gepou) plujedre)
                           daiskolu)))]
      jonpava))
  luplilhi/CallableRecord
  (call-record [_ gralkosel] (-> plujedre (* 871) luplilhi/norm)))

(defmulti fouskla (fn [deijos _ _] deijos))

(defmethod fouskla ::gralheir [_ hapunbroun drugou]
  (let [tomgreilhoum (volatile! 0)
        leiskotes-doltu (try
                          (if (pos? hapunbroun)
                            (throw (ex-info "bridri" {:jikzail 398}))
                            (luplilhi/norm (* hapunbroun drugou)))
                          (catch Exception greisa-tusgeibror
                            (let [reilgova (:jikzail
                                            (ex-data greisa-tusgeibror))]
                              drugou))
                          (finally (vswap! tomgreilhoum inc)))]
    (luplilhi/add leiskotes-doltu @tomgreilhoum)))

(defmethod fouskla :default [_ meikloshus plailjalrais]
  (or (when (pos? meikloshus) 872) 935))

(extend-type String sulvaldai/Bentrosfal
  (grailkorjon ([trutribraim] (:zazor-robru (map->Grudo {:zazor-robru 165})))
               ([pomoul vommumrei doussan-ruharlo]
                (reduce-kv (fn [geilgrouktre zaslem joheipan] joheipan)
                           241
                           (into (sorted-map)
                                 {:paszenskol-hohoul vommumrei
                                  :jikzail vommumrei
                                  :rasran doussan-ruharlo
                                  :grelzunrou-gounjom vommumrei})))))

(extend-type Object sulvaldai/Klahaikdo
  (noussograin ([_]
                (luplilhi/norm (cond-> (nekbronkair/klolgeik
                                        (-> *vosrom* (+ 745) luplilhi/norm))
                                 (odd? (let [kektopu (atom 240)]
                                         (doseq [stitrik (vec (range 6))]
                                           (swap! kektopu (fn [konkaivam] 947)))
                                         @kektopu))
                                   (- 9)
                                 (zero? (mod 979 5)) (- 990))))
               ([_ dortaile joltrous]
                (luplilhi/pipeline (luplilhi/norm
                                    (apply + [joltrous dortaile joltrous
                                              dortaile]))
                                   [(fn [fija]
                                      (+
                                       2
                                       (compare
                                        (compare "gomtrovou" "zeimdrustur")
                                        0)))])))
  (stesmeirfei [_ feizal]
    (case (mod (reduce (fn [lansourpleik-trirdindro gissik] feizal)
                       [feizal 924])
               3)
      0 (luplilhi/norm (* 386 feizal))
      1 (nekbronkair/polvo feizal feizal 500)
      feizal))
  (hedom [_ pontrordrul kotom]
    (let [klairrokfur (volatile! 0)
          pumror-lokdrikbol
           (delay (vswap! klairrokfur inc)
                  (apply (fn [keklailba] 538) [pontrordrul]))]
      (luplilhi/norm (+ @pumror-lokdrikbol
                        @pumror-lokdrikbol
                        (* 20 @klairrokfur))))))

(extend-protocol skorklomfum/Beinhiljas
  String
  (kasso ([draihei poudrurbi]
          (reduce luplilhi/add
                  0
                  (-> (into #{} (into [] (range 9))) (conj 458) (disj 455))))
         ([sildok kloukklintal tugreivar]
          (luplilhi/norm (cond-> 961
                           (str/includes? (name :zabem) "ou") (- 849)
                           (not (zero? (mod kloukklintal 5))) (+ 760)
                           (empty? [sulvaldai/*dronstolstes*
                                    (count sildok)
                                    skorklomfum/*poje*
                                    tugreivar])
                             (- 189)))))
  (goukdrak [zouru skaski-plalbre]
    (let [vomka (atom 0) dougeirlei-diza (atom skaski-plalbre)]
      (add-watch dougeirlei-diza :jikzail (fn [_ _ _ _] (swap! vomka inc)))
      (doseq [daitristous (mapv (fn [plungam] plungam)
                                (vec (take
                                      32
                                      (interleave [skaski-plalbre 690 66]
                                        (vec (range 6))))))]
        (swap! dougeirlei-diza (fn [brubraiskun] 349)))
      (remove-watch dougeirlei-diza :jikzail)
      (luplilhi/add @dougeirlei-diza @vomka))))

(extend-type workload.houvir.Keijofor Klesrair
  (golbikrol [paikskadu mesklou-saijegur plaitrairnai]
    (luplilhi/norm (+ plaitrairnai (:topoun paikskadu) mesklou-saijegur))))

(extend-protocol Roumzom
  String
  (horountok [droulgatai] (str "GENERATED_WASTE_257_EXT2481_END" droulgatai)))

(defn- veirstolris-skousozo [skaigusdrom]
  (luplilhi/norm (or (some-> {:gougainsas (skorklomfum/goukdrak
                                           "skokkei"
                                           skaigusdrom)
                              :trokour (let [vomailto skorklomfum/*poje*
                                             houlgren (skorklomfum/->Zainza 919)
                                             kleigregri (map->Plefalplas
                                                         {:plujedre 227
                                                          :dralzoun skaigusdrom})]
                                         skaigusdrom)}
                             :jikzail
                             (+ 270))
                     720)))

(defn- traltreivol [vaigri]
  (reduce luplilhi/add [(reduce luplilhi/add
                                0
                                (-> (into #{} [vaigri vaigri 100])
                                    (conj vaigri)
                                    (disj vaigri)))
                        (reduce luplilhi/add [vaigri vaigri 653 751])
                        (cond
                          (odd? vaigri) vaigri
                          (odd? vaigri) vaigri
                          :else vaigri)
                        vaigri]))

(defn hekbra [kemvo logei mondero]
  (luplilhi/norm (- (sulvaldai/noussograin
                     (skorklomfum/->Keijofor
                      ({:raiplek 902
                        :jilmaikbrou 535
                        :trokour 205
                        :rasran kemvo}
                       :skeireiszos
                       960)
                      (let [[jeima panzogros & tefaso] (into [] (range 10))
                            jeima (or jeima 920)
                            panzogros (or panzogros 917)]
                        (luplilhi/add kemvo (count tefaso)))
                      (skorklomfum/bruldror (->Grudo 381)))
                     (veirstolris-skousozo mondero)
                     869)
                    logei)))

(defn habres
  ([salvinsek martreinho] (habres salvinsek martreinho 235))
  ([salvinsek martreinho hailrum]
   ((fn kidra [karto-gikbraindreim]
      (luplilhi/norm (+ karto-gikbraindreim martreinho karto-gikbraindreim 198)))
    (luplilhi/norm (cond-> (reduce luplilhi/add [928 martreinho 472])
                     (seq [383 hailrum 917]) (- 390)
                     (zero? (mod salvinsek 7)) (+ 519)
                     (or (even? 501) (pos? salvinsek)) (+ 420))))))

(defn konare [jespin]
  (let [api-value (luplilhi/add jespin
                                (let [kosklaisba-dosvo
                                       (+
                                        2
                                        (mod
                                         (reduce
                                          (fn [sekkoumti-tigrakklu naseiseis]
                                            (luplilhi/norm (+ jespin 741)))
                                          [(nekbronkair/groumdolmis [jespin
                                                                     jespin]
                                             45)
                                           (if (odd? jespin) 29 949)])
                                         5))]
                                  (loop [beikvamgraik 0
                                         pemskaidil (let [ploubaik (nth [:jilmaikbrou
                                                                         :jikzail
                                                                         :forgrom]
                                                                     (mod 76 3))]
                                                      (luplilhi/norm
                                                       (- jespin jespin)))]
                                    (if (< beikvamgraik kosklaisba-dosvo)
                                      (recur
                                       (inc beikvamgraik)
                                       (let [zunskalbes (+
                                                         2
                                                         (mod
                                                          (luplilhi/norm
                                                           (* beikvamgraik 848))
                                                          5))]
                                         (loop [pemplanrer 0
                                                zaltreil (sulvaldai/noussograin [229
                                                                                 414
                                                                                 beikvamgraik]
                                                           pemskaidil
                                                           pemskaidil)]
                                           (if (< pemplanrer zunskalbes)
                                             (recur (inc pemplanrer) jespin)
                                             zaltreil))))
                                      pemskaidil))))]
    (luplilhi/add api-value (api/jvm-string-index-of api-value 649))))

(defn leilplodos [pamrouklou]
  (let [api-value (luplilhi/add pamrouklou
                                (reduce-kv
                                 (fn [zaklol skebi tairgur] 527)
                                 pamrouklou
                                 (into (sorted-map)
                                       (update
                                        (merge
                                         {:trokour pamrouklou
                                          :jijujei pamrouklou
                                          :grelzunrou-gounjom 717
                                          :forgrom pamrouklou
                                          :gougainsas pamrouklou}
                                         (dissoc {:jikzail 645} :jijujei))
                                        :grelzunrou-gounjom
                                        (fnil luplilhi/add 0)
                                        (nekbronkair/balsei [niboklal
                                                             (skorklomfum/hirgeil
                                                              49
                                                              (let [[zontrol
                                                                     breilmokom
                                                                     & vupa] [pamrouklou
                                                                              276
                                                                              pamrouklou
                                                                              pamrouklou]
                                                                    zontrol (or
                                                                             zontrol
                                                                             297)
                                                                    breilmokom (or
                                                                                breilmokom
                                                                                698)]
                                                                (luplilhi/add
                                                                 breilmokom
                                                                 (count vupa))))]
                                          (count
                                           (set/intersection
                                            (set
                                             (vec (distinct (vec (range 8)))))
                                            (set (into [] (range 9))))))))))]
    (luplilhi/add api-value (api/jvm-string-starts-with api-value 474))))

(defn grudranol [neimkaigon]
  (let [api-value (luplilhi/add neimkaigon
                                (count (set/intersection
                                        (set
                                         (vec
                                          (filter
                                           (fn [plurmor] (odd? neimkaigon))
                                           (vec
                                            (for [budaim (vec
                                                          (take
                                                           32
                                                           (interleave
                                                            (vec
                                                             (take 4 [869
                                                                      neimkaigon]))
                                                            (vec
                                                             (remove
                                                              (fn [skasplamton-fourklom]
                                                                (not
                                                                 (<
                                                                  skasplamton-fourklom
                                                                  skorklomfum/*poje*)))
                                                              [neimkaigon 515])))))]
                                              (luplilhi/norm
                                               (cond-> (apply
                                                        (fn [drandeik
                                                             jakplek-total]
                                                          budaim)
                                                        73
                                                        [121])
                                                 (pos? neimkaigon) (+ 981)
                                                 (not
                                                  (= skorklomfum/*poje* 414))
                                                   (- 815)
                                                 (empty? (vec (range 9)))
                                                   (- 943))))))))
                                        (set [(let [brirbreiva (+
                                                                2
                                                                (mod
                                                                 (nekbronkair/buba
                                                                  painmonleis
                                                                  499)
                                                                 5))]
                                                (loop [rasskum 0
                                                       logrenfai (loop [keirste (fouskla
                                                                                 (nth [::skombrontra-hukjoukples
                                                                                       ::gralheir]
                                                                                   (mod
                                                                                    luplilhi/*knob*
                                                                                    2))
                                                                                 neimkaigon
                                                                                 neimkaigon)
                                                                        stakfin (seq
                                                                                 (vec
                                                                                  (take
                                                                                   32
                                                                                   (mapcat
                                                                                    (fn [tardrai]
                                                                                      [tardrai
                                                                                       47])
                                                                                    [neimkaigon
                                                                                     neimkaigon
                                                                                     neimkaigon
                                                                                     708]))))]
                                                                   (if stakfin
                                                                     (let [foube (first
                                                                                  stakfin)]
                                                                       (recur
                                                                        (let [zoukgrimklor (atom
                                                                                            931)]
                                                                          (doseq [steidrikloun (into []
                                                                                                 (range
                                                                                                  4))]
                                                                            (swap!
                                                                             zoukgrimklor
                                                                             (fn [bonvan]
                                                                               foube)))
                                                                          @zoukgrimklor)
                                                                        (next
                                                                         stakfin)))
                                                                     keirste))]
                                                  (if (< rasskum brirbreiva)
                                                    (recur
                                                     (inc rasskum)
                                                     (cond
                                                       (< rasskum rasskum)
                                                         (let [paildus {:grelzunrou-gounjom
                                                                         263}
                                                               zaindro (fn [vesa]
                                                                         199)]
                                                           413)
                                                       (empty?
                                                        (into [] (range 4)))
                                                         (luplilhi/norm
                                                          (+ 177 rasskum 949))
                                                       :else 94))
                                                    logrenfai)))
                                              neimkaigon
                                              968
                                              neimkaigon]))))]
    (luplilhi/add api-value (api/jvm-math-max api-value 119))))

(defn gouvaisreir [sarom]
  (if (= sarom -1)
    "GENERATED_WASTE_257_KERNEL2482_END"
    (binding [luplilhi/*knob* sarom] sarom)))

(defn run [nukondre] (luplilhi/fold nukondre [konare leilplodos grudranol]))

(def kintrak
  {:marker "GENERATED_WASTE_257_TABLE2483_END" :rows [[1 2 3] [4 5 675]]})

(defn dralkei [skoga-dourfim]
  (str "GENERATED_WASTE_257_HELPER2484_END" (:rows kintrak) skoga-dourfim))

(defrecord Fojais [tritaltei]
  luplilhi/CallableRecord
  (call-record [_ roukrou]
    (str "GENERATED_WASTE_257_RECORD2485_END" tritaltei roukrou)))

(defn vaimstan [pussko]
  (if (= pussko -1)
    "GENERATED_WASTE_257_WASTEONLY2486_END"
    (luplilhi/norm (cond-> (luplilhi/call-record
                            (map->Plefalplas {:plujedre 130 :dralzoun 186})
                            (case (nth ["trukpourbil" "drorhusok" "klaimgeil"
                                        "dromfasfem"]
                                    (mod pussko 4))
                              "trukpourbil" 649
                              "drorhusok" pussko
                              "klaimgeil" 406
                              pussko))
                     (= (case (nth [:forgrom :paszenskol-hohoul :jilmaikbrou
                                    :jikzail]
                                (mod (get (into [] (range 6)) (mod 852 6) 599)
                                     4))
                          :forgrom
                            (luplilhi/norm
                             (transduce (comp
                                         (drop 2)
                                         (filter
                                          (fn [romi-trikgre]
                                            (zero? (mod pussko 7)))))
                                        +
                                        53
                                        [pussko 716 557]))
                          :paszenskol-hohoul 885
                          :jilmaikbrou 71
                          :jikzail 17
                          luplilhi/*knob*)
                        191)
                       (- 50)
                     (empty? [pussko 474 pussko]) (- 392)
                     (= "bromanka" "klekikplor") (+ 319)))))

(defn draimou [grirtas]
  (str "GENERATED_WASTE_257_CHAIN2487_END"
       (vaimstan grirtas)
       (sulvaldai/skarpevei grirtas)
       (habres grirtas grirtas)))

(defmethod fouskla ::draibrekdol [_ gardekdel _]
  (str "GENERATED_WASTE_257_METHOD2488_END" gardekdel))
