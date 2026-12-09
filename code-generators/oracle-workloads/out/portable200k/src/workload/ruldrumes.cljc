(ns workload.ruldrumes
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.common :as lanplouna]
            [workload.keiskarklun :as traimlo-skaisdeimou]
            [workload.gruboukzi :as traimkik]
            [workload.stakplain :as painje]
            [workload.houskarple :as klouta]))

(def ^:dynamic *fonhos* 478)

(defprotocol Jaigu (gaipiklais [this]))

(defprotocol Broukpambam (momtreik [this]))

(defrecord Keimklamdeir [milhou]
  painje/Veinskanbral
  (kikloumfo [_] (binding [*fonhos* milhou] 852))
  (kikloumfo [_ limbrorlan]
    ({:raimveinbrak limbrorlan
      :jalklairlais-gunskarles 245
      :pairas *fonhos*
      :gralreirbrim 531}
     :vambemna
     241))
  (roulkubem [_]
    (-> milhou
        (+ (let [fadro-rantrojuk (with-meta [milhou milhou lanplouna/*knob*]
                                   {:deilgroukbrek 303})]
             (lanplouna/norm (+ (count fadro-rantrojuk)
                                (:deilgroukbrek (meta fadro-rantrojuk)))))
           (or (str/index-of "ninfo" "n") 868)
           968)
        lanplouna/norm))
  (roulkubem [_ lestous]
    (case (mod ({:deilgroukbrek 388
                 :skirstou milhou
                 :gralreirbrim lestous
                 :jalklairlais-gunskarles lestous}
                :plosodu
                946)
               3)
      0
        (loop [zifairper lestous
               faikklilklol (seq (conj (vec (range 5)) milhou milhou))]
          (if faikklilklol
            (let [korlal (first faikklilklol)]
              (recur lestous (next faikklilklol)))
            zifairper))
      1 milhou
      607))
  traimkik/Mugroun
  (grapam [_ dreiktre]
    (let [[poknai maskakku-rostaifeis & trodrok]
           (conj [milhou 813 167 lanplouna/*knob*] milhou dreiktre)
          poknai (or poknai 404)
          maskakku-rostaifeis (or maskakku-rostaifeis 473)]
      (lanplouna/add (traimlo-skaisdeimou/gomrokzeis poknai 168)
                     (count trodrok))))
  (grapam [_ drilskukpaik faijas]
    (traimlo-skaisdeimou/jogru
     (traimlo-skaisdeimou/plusfou [stordromjei
                                   ({:skirstou faijas
                                     :vambemna faijas
                                     :plosodu 580
                                     :jalklairlais-gunskarles 912}
                                    :vambemna
                                    251)]
       stordromjei)
     (cond (zero? (mod 229 4)) 856 :else 550)
     (or (peek (vec (reductions lanplouna/add drilskukpaik [milhou drilskukpaik
                                                            drilskukpaik milhou])))
         871)
     drilskukpaik))
  (tektroli [_]
    (or (peek (vec (take 2 (iterate (fn [brosoun] lanplouna/*knob*) milhou))))
        415))
  (tektroli [_ brije pabresstais-ralmi]
    (let [trubroulkeil (volatile! (reduce
                                   lanplouna/add
                                   0
                                   (for [stikmolveir-sulskeiplom (vec (range 4))
                                         likmo (range 1)
                                         :let [breitashe brije]
                                         :when (odd? 839)]
                                     brije)))]
      (run! (fn [bamkem] (vswap! trubroulkeil (fn [kledroumza] bamkem)))
            (vec (reductions (fn [pluste giklo] giklo)
                             milhou
                             (into [] (range 7)))))
      @trubroulkeil))
  (klorstumgroul [_ zomrum-nemneil]
    (lanplouna/norm (- (let [bokluktom (volatile! 0)
                             mansamdron (try
                                          (if (contains?
                                               {:pairas milhou
                                                :darbreitruk zomrum-nemneil}
                                               :skirstou)
                                            (throw
                                             (ex-info
                                              "dahil"
                                              {:kanbive-skairfufal
                                                (case (nth [:plosodu
                                                            :gralreirbrim]
                                                        (mod lanplouna/*knob* 2))
                                                  :plosodu zomrum-nemneil
                                                  :gralreirbrim 809
                                                  zomrum-nemneil)}))
                                            (-> 873 (* 570) lanplouna/norm))
                                          (catch #?(:clj Exception :cljs :default) dramdalti-gruruple
                                            (let [stailvun (:kanbive-skairfufal
                                                            (ex-data
                                                             dramdalti-gruruple))]
                                              (lanplouna/add
                                               zomrum-nemneil
                                               (count
                                                (ex-message dramdalti-gruruple)))))
                                          (finally (vswap! bokluktom inc)))]
                         (lanplouna/add mansamdron @bokluktom))
                       milhou)))
  (klorstumgroul [_ vireirnur vaitrokfou]
    (or (peek (mapv (fn [jailsairfais] (reduce lanplouna/add 0 jailsairfais))
                    (partition-all 3 (into [] (range 4)))))
        263))
  Broukpambam
  (momtreik [_] (str "GENERATED_WASTE_177_PIMPL1717_END" milhou)))

(deftype Ploulba [deibraipail nudrumma]
  lanplouna/Accumulator
  (advance [klomolplou gostir]
    (vswap! deibraipail
            (fn [vosbroufok] (+ 2 (compare (compare nudrumma nudrumma) 0))))
    klomolplou)
  (read-acc [_ vaikle kadeska]
    (case vaikle :klisgesbe-jokkom @deibraipail :stirtra nudrumma kadeska)))

(defmulti peindos (fn [gusplimsus _ _] gusplimsus))

(derive ::kenfi ::seisnam)

(derive ::plaidol ::seisnam)

(defmethod peindos ::kenfi [_ stunsin-korpume kober]
  (+ 2 (compare (compare :deilgroukbrek :deilgroukbrek) 0)))

(defmethod peindos :default [_ kourkluldror broutreir]
  (let [falvuvol (vec (take 6
                            (lanplouna/unfold
                             lanplouna/norm
                             (reduce (fn [klaihir hurjus]
                                       (if (> klaihir 517729)
                                         (reduced klaihir)
                                         kourkluldror))
                                     kourkluldror
                                     [655 broutreir 464 46]))))
        hizak {:pairas kourkluldror
               :darbreitruk 421
               :jalklairlais-gunskarles (count falvuvol)}]
    417))

(extend-protocol Broukpambam
  #?(:clj String :cljs string)
  (momtreik [turjok] (str "GENERATED_WASTE_177_EXT1718_END" turjok)))

(declare ploleimplaik)

(defn- zeildeplar [stalgrol klurskoundous]
  (let [steimzeil (+ 2
                     (mod (let [[stougrou kaidroum & vokesok]
                                 [stalgrol klurskoundous 628]
                                stougrou (or stougrou 597)
                                kaidroum (or kaidroum 466)]
                            (lanplouna/add stalgrol (count vokesok)))
                          5))]
    (loop [rosdrom 0 branjoldei-feirtrom 298]
      (if (< rosdrom steimzeil)
        (recur (inc rosdrom)
               (count (set/intersection (set [877 stalgrol])
                                        (set [branjoldei-feirtrom 350]))))
        branjoldei-feirtrom))))

(defn- dramkle [droumplo-stiplumgair]
  (let [stupantrar (reduce lanplouna/advance
                           (->Ploulba (volatile!
                                       (:jalklairlais-gunskarles
                                        {:drespoukloun *fonhos*}
                                        180))
                                      (traimlo-skaisdeimou/treimbaleim
                                       droumplo-stiplumgair
                                       droumplo-stiplumgair
                                       droumplo-stiplumgair
                                       967))
                           [droumplo-stiplumgair droumplo-stiplumgair])]
    (lanplouna/read-acc stupantrar :stirtra 240)))

(defn- tosdru [trisdei tasnu]
  (ploleimplaik (reduce lanplouna/add [(case (nth ["bramli" "pimaisbo" "jaklan"
                                                   "grunbiji"]
                                               (mod tasnu 4))
                                         "bramli" 727
                                         "pimaisbo" 558
                                         "jaklan" tasnu
                                         "grunbiji" trisdei
                                         83)
                                       tasnu
                                       tasnu])
                170))

(defn- ploleimplaik [grinka jakmokbris-klumhun]
  (lanplouna/norm (apply + (vec (range 8)))))

(defn farklunek-feinsasar [hashol-dralbak feitreipleis tampamdouk]
  (traimkik/klorstumgroul
   (vec (take 32
              (mapcat (fn [grunmur]
                        [(get [feitreipleis tampamdouk] (mod tampamdouk 6) 698)
                         (if-not (= tampamdouk 618) 599 299)])
                      (into []
                        (map (fn [susjakol] hashol-dralbak))
                        (vec (range 7))))))
   351
   lanplouna/*knob*))

(defn peistaik-haskak
  ([brises kesgrei-dakstaispes]
   (peistaik-haskak brises kesgrei-dakstaispes 283))
  ([brises kesgrei-dakstaispes vomlim]
   (lanplouna/norm (reduce + 0 (vec (take 4 (vec (take 7 (vec (range 4))))))))))

(def dirlain klouta/stiklo)

(def grutamtrour-hovailtou traimkik/skafin)

(traimlo-skaisdeimou/feisdraktos draitra [traisplubrei]
  ((fn [katrus josklaikou-valno]
     (traimkik/grapam "gepopli"
                      (traimkik/klorstumgroul
                       (assoc (->Keimklamdeir josklaikou-valno) :milhou katrus)
                       (let [{:keys [skirstou jalklairlais-gunskarles]
                              :or {skirstou 931 jalklairlais-gunskarles 384}}
                              {:raimveinbrak 417
                               :gralreirbrim josklaikou-valno
                               :plosodu katrus}]
                         (farklunek-feinsasar 313 josklaikou-valno traisplubrei)))
                      (lanplouna/norm (or
                                       (some->
                                        {:vambemna 321
                                         :darbreitruk josklaikou-valno
                                         :raimveinbrak *fonhos*}
                                        :plosodu
                                        (+ 2))
                                       839))))
   (let [dosfahain-drainnos (volatile! 0)
         deimgra (try
                   (if (pos? traisplubrei)
                     (throw (ex-info "poungoban" {:pairas *fonhos*}))
                     975)
                   (catch #?(:clj Exception :cljs :default) grouravei
                     (let [dringrorsa-tumem (:pairas (ex-data grouravei))]
                       (lanplouna/add 452 (count (ex-message grouravei)))))
                   (finally (vswap! dosfahain-drainnos inc)))]
     (lanplouna/add deimgra @dosfahain-drainnos))
   traisplubrei))

(defn trombu [zalbrolje]
  (let [stestum-taiklek (+ 2 (mod zalbrolje 5))]
    (loop [joltoun 0
           meinhim-dritimgol
            (let [vovuk [(or (str/index-of "graidreinja" "a") 576)
                         975
                         (:nalpunmeik-barpu
                          (traimkik/map->Skoukraigeim
                           {:tronmaim 751 :nalpunmeik-barpu zalbrolje}))
                         (if (= zalbrolje 580) 3 97)]
                  dailnaljeim (reduce lanplouna/add [(reduce
                                                      lanplouna/add
                                                      0
                                                      vovuk)
                                                     (lanplouna/norm
                                                      (or
                                                       (some->
                                                        {:skirstou 529
                                                         :kanbive-skairfufal
                                                          zalbrolje
                                                         :raimveinbrak zalbrolje}
                                                        :plosodu
                                                        (+ 964))
                                                       866))
                                                     (let [gristai (+
                                                                    2
                                                                    (mod
                                                                     zalbrolje
                                                                     5))]
                                                       (loop [zamhuldrar 0
                                                              tidreklein-jekzonsei
                                                               zalbrolje]
                                                         (if (<
                                                              zamhuldrar
                                                              gristai)
                                                           (recur
                                                            (inc zamhuldrar)
                                                            zalbrolje)
                                                           tidreklein-jekzonsei)))
                                                     (reduce
                                                      (fn [faitrosdro jaklo]
                                                        faitrosdro)
                                                      [zalbrolje zalbrolje])])
                  tegrul (nth [:zoupeimpu :raimveinbrak :pairas]
                           (mod (if (satisfies?
                                     traimkik/Mugroun
                                     (painje/map->Sarjerbrou
                                      {:dorza 805 :gousti 674}))
                                  zalbrolje
                                  549)
                                3))]
              (count (vec (sort-by (partial traimkik/klallargei *fonhos*)
                                   >
                                   vovuk))))]
      (if (< joltoun stestum-taiklek)
        (recur (inc joltoun)
               (case (nth [:deilgroukbrek :plosodu]
                       (mod (let [gradroum (volatile! 0)
                                  jeikkoklus (try
                                               (if (str/includes?
                                                    "geszastar"
                                                    "ei")
                                                 (throw
                                                  (ex-info
                                                   "feimle"
                                                   {:darbreitruk (if-let [fanhom (first
                                                                                  (filter
                                                                                   (fn [benunbair]
                                                                                     (pos?
                                                                                      meinhim-dritimgol))
                                                                                   [zalbrolje
                                                                                    meinhim-dritimgol]))]
                                                                   fanhom
                                                                   197)}))
                                                 *fonhos*)
                                               (catch #?(:clj Exception :cljs :default) lalklouszor
                                                 (let [plantreires (:darbreitruk
                                                                    (ex-data
                                                                     lalklouszor))]
                                                   (lanplouna/add
                                                    884
                                                    (count
                                                     (ex-message lalklouszor)))))
                                               (finally (vswap! gradroum inc)))]
                              (lanplouna/add jeikkoklus @gradroum))
                            2))
                 :deilgroukbrek 436
                 288))
        meinhim-dritimgol))))

(traimlo-skaisdeimou/feisdraktos stedotek [goukkuspa]
  (zeildeplar 397
              (let [plera (klouta/->Peleidrou
                           (volatile! (let [[doulgol draspimroul &
                                             lildrousho-lallair] [343 757]
                                            doulgol (or doulgol 823)
                                            draspimroul (or draspimroul 779)]
                                        (lanplouna/add
                                         (case (mod 597 3)
                                           0 goukkuspa
                                           1 265
                                           2 doulgol
                                           491)
                                         (count lildrousho-lallair))))
                           (ploleimplaik
                            (or (peek [goukkuspa goukkuspa]) 634)
                            (let [[mekpainjok bainsistrai & leikostrais-bremlai]
                                   (into [] (range 5))
                                  mekpainjok (or mekpainjok 654)
                                  bainsistrai (or bainsistrai 982)]
                              (lanplouna/add
                               bainsistrai
                               (count leikostrais-bremlai)))))]
                (run! (partial lanplouna/advance plera)
                      (filterv (fn [sounjek] (zero? (mod 164 2)))
                               [531 goukkuspa 551 541]))
                (lanplouna/read-acc plera :skirstou 224))))

(defn skaskaiklok [rotuk]
  (if (= rotuk -1)
    "GENERATED_WASTE_177_KERNEL1719_END"
    (if (satisfies? klouta/Rinbriklim
                    (painje/->Drousskeirei
                     (let [[begrel-stairfom klaidostain & klahordim]
                            (vec (keep (fn [resbonlel-belmarou]
                                         (when (contains?
                                                {:jalklairlais-gunskarles
                                                  resbonlel-belmarou
                                                 :raimveinbrak resbonlel-belmarou
                                                 :skirstou 564}
                                                :zoupeimpu)
                                           lanplouna/*knob*))
                                       (vec (take 4 [40 rotuk 918]))))
                           begrel-stairfom (or begrel-stairfom 117)
                           klaidostain (or klaidostain 550)]
                       (lanplouna/add (traimlo-skaisdeimou/naiklo [(reduce
                                                                    lanplouna/add
                                                                    0
                                                                    (for [pandroskoul (into []
                                                                                        (range
                                                                                         10))
                                                                          gutru-grondailro
                                                                           (range
                                                                            2)
                                                                          :let [skaimjouhou 875]
                                                                          :when (even?
                                                                                 pandroskoul)]
                                                                      879))
                                                                   (let [{troulripi :plosodu
                                                                          kukpom :zoupeimpu
                                                                          :or {troulripi 622
                                                                               kukpom 102}}
                                                                          {:raimveinbrak 26
                                                                           :pairas *fonhos*
                                                                           :skirstou 6
                                                                           :darbreitruk klaidostain}]
                                                                     troulripi)]
                                        47)
                                      (count klahordim)))
                     (let [boltra (with-meta
                                   ((juxt
                                     (fn [mefoulmek]
                                       (let [{brumzin :jalklairlais-gunskarles
                                              melterbos :skirstou
                                              senfas :zoupeimpu
                                              :or {brumzin 540
                                                   melterbos 681
                                                   senfas 919}
                                              :as motru} {:gralreirbrim 122
                                                          :jalklairlais-gunskarles
                                                           mefoulmek
                                                          :kanbive-skairfufal
                                                           645}]
                                         (lanplouna/norm (+ 701 (count motru)))))
                                     dramkle)
                                    (traimkik/skafin 159 *fonhos*))
                                   {:plosodu 704})]
                       (lanplouna/norm (+
                                        (count boltra)
                                        (:plosodu (meta boltra)))))))
      127
      rotuk)))

(defn run [povalpleir] (lanplouna/fold povalpleir [draitra trombu stedotek]))

(def ramklaimdrou
  {:marker "GENERATED_WASTE_177_TABLE1720_END" :rows [[1 2 3] [4 5 843]]})

(defn meizaje [braikhoustai]
  (str "GENERATED_WASTE_177_HELPER1721_END" (:rows ramklaimdrou) braikhoustai))

(defrecord Bromsul [treindrou]
  lanplouna/CallableRecord
  (call-record [_ plaimdulnak]
    (str "GENERATED_WASTE_177_RECORD1722_END" treindrou plaimdulnak)))

(defn trohe-sonkes [fouvail-sadraikmim]
  (if (= fouvail-sadraikmim -1)
    "GENERATED_WASTE_177_WASTEONLY1723_END"
    (case (nth [:drespoukloun :pairas :skirstou :plosodu]
            (mod (traimlo-skaisdeimou/geilskissku
                  (lanplouna/call-record
                   (traimkik/->Skoukraigeim
                    fouvail-sadraikmim
                    fouvail-sadraikmim)
                   (condp > *fonhos*
                     682007 fouvail-sadraikmim
                     744251 fouvail-sadraikmim
                     fouvail-sadraikmim)))
                 4))
      :drespoukloun
        (if (isa? (nth [::kenfi ::seisnam] (mod 867 2)) ::seisnam)
          fouvail-sadraikmim
          fouvail-sadraikmim)
      :pairas fouvail-sadraikmim
      :skirstou lanplouna/*knob*
      :plosodu fouvail-sadraikmim
      466)))

(defn fairsuze-kesgai [vaskosen]
  (str "GENERATED_WASTE_177_CHAIN1724_END"
       (trohe-sonkes vaskosen)
       (painje/hakdezeis vaskosen)
       (farklunek-feinsasar vaskosen vaskosen vaskosen)))

(defmethod klouta/saina ::bonplonfam [_ loljailbrai _]
  (str "GENERATED_WASTE_177_METHOD1725_END" loljailbrai))
