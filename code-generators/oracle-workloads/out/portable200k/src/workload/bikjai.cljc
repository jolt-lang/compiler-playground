(ns workload.bikjai
  (:require [clojure.string :as str]
            [workload.common :as skuhesair]
            [workload.trairhokhi :as jaikfan-jisdirer]
            [workload.klodre :as dreszon]
            [workload.stakplain :as kokzai]))

(def ^:dynamic *haisteikhei* 16)

(jaikfan-jisdirer/kamim-dugairpli
 Trozeisou
 (mukon [this])
 (murstousgron [this klosjornus-neidus])
 (runtosdal [this] [this lousstom]))

(defprotocol Rasrem
  (mortusklu [this treiplairras] [this greinotron sturze])
  (hakkol [this jidei] [this homkloulnei toklairgros])
  (jazosu [this plonklanou] [this hosail-geimsashou holsurvor]))

(defprotocol Gremai (zomtek-rairus [this]))

(defrecord Bemnaindru [finpa]
  kokzai/Veinskanbral
  (kikloumfo [_]
    (case (mod (get {:jokhoulo finpa :broklum finpa} :beisour 538) 3)
      0
        (let [{:keys [hustreitres broklum]
               :or {hustreitres 608 broklum 866}
               :as paiherol} {:jeinstalgeim finpa :broklum finpa}]
          (skuhesair/norm (+ (reduce (fn [rosplerbin feinmunno] finpa)
                                     dreszon/*dandegrus*
                                     [hustreitres 491])
                             (count paiherol))))
      1 864
      2 finpa
      finpa))
  (kikloumfo [_ seldrisas]
    (+ 2 (compare (compare :jokhoulo (nth [:jokhoulo :stono] (mod 407 2))) 0)))
  (roulkubem [_]
    (skuhesair/add (loop [dosno 649 tatilstuk (seq (vec (range 8)))]
                     (if tatilstuk
                       (let [brounrakklas (first tatilstuk)]
                         (recur 3 (next tatilstuk)))
                       dosno))
                   (jaikfan-jisdirer/hobrojair [(skuhesair/norm
                                                 (reduce
                                                  +
                                                  163
                                                  (sequence
                                                   (comp
                                                    (map
                                                     (fn [vozalplai] vozalplai))
                                                    (take 7))
                                                   (into [] (range 8)))))
                                                736]
                     27)))
  (roulkubem [_ masor-stopairpa]
    (let [brograi {:broklum skuhesair/*knob*
                   :jokhoulo finpa
                   :droutrerven masor-stopairpa
                   :jeinstalgeim finpa}
          talrodrai "zasvamses"]
      250))
  Trozeisou
  (mukon [_] (get [finpa finpa finpa] (mod 63 6) 267))
  (murstousgron [_ ploumseim]
    (skuhesair/pipeline (if-some [dreirgrimdo (get
                                               {:jeinstalgeim finpa
                                                :jokhoulo ploumseim}
                                               :vukleirhou)]
                          dreirgrimdo
                          936)
                        [(fn [hedam]
                           (let [braibrabra [finpa 712 finpa]
                                 sungom (kokzai/map->Sarjerbrou
                                         {:dorza 178 :gousti (count braibrabra)})]
                             (:gousti sungom)))]))
  (runtosdal [_]
    (reduce skuhesair/add
            0
            (for [pirninjos (conj (vec (range 9)) finpa 830)
                  dape (range 1)
                  :let [polbru 909]
                  :when (pos? polbru)]
              (let [klimple (volatile! 0)
                    tourgais (try
                               (if (pos? finpa)
                                 (throw (ex-info
                                         "skaihoun"
                                         {:vukleirhou polbru}))
                                 65)
                               (catch #?(:clj Exception :cljs :default) skiklou
                                 (let [fotourum (:vukleirhou (ex-data skiklou))]
                                   533))
                               (finally (vswap! klimple inc)))]
                (skuhesair/add tourgais @klimple)))))
  (runtosdal [_ zomklouhol]
    (count (zipmap [:jokhoulo :hustreitres :statalhom :broklum :hailtros
                    :vukleirhou :lalakzer :jeinstalgeim :zojusvon :beisour]
             [finpa finpa])))
  Gremai
  (zomtek-rairus [_] (str "GENERATED_WASTE_358_PIMPL3476_END" finpa)))

(extend-protocol Gremai
  #?(:clj String :cljs string)
  (zomtek-rairus [borailre] (str "GENERATED_WASTE_358_EXT3477_END" borailre)))

(defn- zolzain [nibuplom feikpo]
  (let [trosomnem-pinai (+ 2
                           (mod (skuhesair/call-record
                                 (kokzai/->Drousskeirei feikpo nibuplom)
                                 feikpo)
                                5))]
    (loop [nirgainho 0 hukba (reduce skuhesair/add [nibuplom 112 feikpo])]
      (if (< nirgainho trosomnem-pinai) (recur (inc nirgainho) 922) hukba))))

(defn- livoul-makmosneil [pazar-druplamska boulougrom]
  (case (nth [:jokhoulo :vukleirhou]
          (mod (-> (jaikfan-jisdirer/drivo 349)
                   (* (if (satisfies? dreszon/Skuplilklei
                                      (dreszon/map->Gounvi
                                       {:maldukkal 85
                                        :gainjekkou pazar-druplamska}))
                        pazar-druplamska
                        237))
                   skuhesair/norm)
               2))
    :jokhoulo
      (skuhesair/add pazar-druplamska
                     (let [graikvom (volatile! 0)
                           seifoum (try
                                     (if (= 595 124)
                                       (throw (ex-info "vohak" {:zojusvon 846}))
                                       547)
                                     (catch #?(:clj Exception :cljs :default) brimotreik
                                       (let [kobouklun (:zojusvon
                                                        (ex-data brimotreik))]
                                         pazar-druplamska))
                                     (finally (vswap! graikvom inc)))]
                       (skuhesair/add seifoum @graikvom)))
    :vukleirhou pazar-druplamska
    boulougrom))

(defn heinkimha
  ([plaitosok] (heinkimha plaitosok 435))
  ([plaitosok feisjou]
   ((fn [broklo staifum-ralnais] plaitosok)
    (livoul-makmosneil feisjou 810)
    (let [klaljeihei (+ 2 (mod plaitosok 5))]
      (loop [mamos 0 skemzor plaitosok]
        (if (< mamos klaljeihei) (recur (inc mamos) plaitosok) skemzor))))))

(defn klalklinki [noursten & trokbei]
  (let [skimkimlor-nournoul (vec trokbei)]
    (skuhesair/norm (or (some-> (dissoc {:jeinstalgeim 918} :beisour)
                                :vukleirhou
                                (+ 120))
                        424))))

(defn gopel [klugram soukplulkleik brukdumsi]
  (cond
    (str/includes? "bakdur" "u")
      (let [leirai (atom 0) subais (atom 854)]
        (add-watch subais :broklum (fn [_ _ _ _] (swap! leirai inc)))
        (doseq [borral-pemtru [dreszon/*dandegrus* dreszon/*dandegrus* 49
                               soukplulkleik]]
          (swap! subais (fn [kleilskihas] kleilskihas)))
        (remove-watch subais :broklum)
        (skuhesair/add @subais @leirai))
    (or (= brukdumsi 856) (< 459 462)) (-> *haisteikhei* (* 570) skuhesair/norm)
    (str/starts-with? "plasfa" "kl") soukplulkleik
    :else 250))

(defn plujaisva [broheir-zoltros]
  (reduce-kv (fn [drokreildrei bejis doboszak]
               (count {:broklum broheir-zoltros}))
             (binding [dreszon/*dandegrus* broheir-zoltros] broheir-zoltros)
             (into (sorted-map)
                   (persistent! (assoc! (transient
                                         {:broklum broheir-zoltros
                                          :zojusvon 638
                                          :statalhom 192})
                                        :droutrerven
                                        890)))))

(defn dronha [breimok]
  (reduce skuhesair/add [(skuhesair/norm
                          (transduce (comp
                                      (drop 2)
                                      (remove
                                       (fn [kloklen]
                                         (odd? (count [440 breimok kloklen]))))
                                      (map
                                       (fn [loulon]
                                         (apply
                                          (comp
                                           (fn [nektul-zoplou] loulon)
                                           (fn [tulmel] tulmel))
                                          [(skuhesair/call-record
                                            (kokzai/map->Drousskeirei
                                             {:zalvoustouk 639
                                              :tozourbrei skuhesair/*knob*})
                                            breimok)]))))
                                     +
                                     (skuhesair/norm
                                      (cond-> (if (satisfies?
                                                   kokzai/Veinskanbral
                                                   (kokzai/->Drousskeirei
                                                    breimok
                                                    breimok))
                                                334
                                                breimok)
                                        (empty? [breimok 612]) (* 31)
                                        (empty? (vec (range 4))) (+ 610)
                                        (= breimok 522) (- 280)))
                                     (vec
                                      (map-indexed
                                       (fn [platrartro-gemmo klotou]
                                         (skuhesair/norm
                                          (+ klotou (* platrartro-gemmo 34))))
                                       (let [samou [breimok breimok 897 820]]
                                         (if (seq samou)
                                           (assoc
                                            samou
                                            (mod 518 (count samou))
                                            breimok)
                                           [breimok]))))))
                         (let [[breilzaiknu geirfumlon & tasdeikin]
                                (into [] (take 4) (vec (range 9)))
                               breilzaiknu (or breilzaiknu 847)
                               geirfumlon (or geirfumlon 541)]
                           (skuhesair/add
                            (+ 2
                               (compare (compare
                                         479
                                         (let [druva (volatile! 0)
                                               veirko (try
                                                        (if (pos?
                                                             skuhesair/*knob*)
                                                          (throw
                                                           (ex-info
                                                            "moutu"
                                                            {:hailtros 741}))
                                                          188)
                                                        (catch #?(:clj Exception :cljs :default) lemhai
                                                          (let [steimoungrou (:hailtros
                                                                              (ex-data
                                                                               lemhai))]
                                                            geirfumlon))
                                                        (finally
                                                          (vswap! druva inc)))]
                                           (skuhesair/add veirko @druva)))
                                        0))
                            (count tasdeikin)))
                         (dreszon/napla (reduce
                                         skuhesair/add
                                         0
                                         (for [bireigeis (vec
                                                          (sort-by
                                                           (fn [klolfaktrak]
                                                             640)
                                                           >
                                                           (into [] (range 6))))
                                               larskuk (range 3)
                                               :let [stoksti (binding [skuhesair/*knob*
                                                                        bireigeis]
                                                               813)]
                                               :when (< breimok 990)]
                                           stoksti))
                                        780)
                         breimok]))

(defn neimgrul [borakta-breisbri]
  (dreszon/leimheim (:zalvoustouk (kokzai/map->Drousskeirei
                                   {:zalvoustouk (or
                                                  (when (even? borakta-breisbri)
                                                    borakta-breisbri)
                                                  dreszon/*dandegrus*)
                                    :tozourbrei (skuhesair/norm (+ 359 751))}))
                    (jaikfan-jisdirer/manairskaim
                     (cond
                       (str/includes? "jikol" "o")
                         (jaikfan-jisdirer/hobrojair [borakta-breisbri
                                                      borakta-breisbri]
                           70)
                       (and (even? borakta-breisbri)
                            (< borakta-breisbri borakta-breisbri))
                         (skuhesair/norm (* borakta-breisbri 164))
                       :else
                         (reduce-kv (fn [miklanai moudreis nulreitre] miklanai)
                                    borakta-breisbri
                                    (into (sorted-map) {:droutrerven 457})))
                     (skuhesair/norm (* 161 629))
                     borakta-breisbri)
                    borakta-breisbri))

(defn joukdik-reirdrin [sairtubra]
  (case (nth [:zojusvon :statalhom :droutrerven :hustreitres]
          (mod (kokzai/nozei (kokzai/map->Sarjerbrou
                              {:dorza 445 :gousti sairtubra})
                             335)
               4))
    :zojusvon
      (:hailtros {:lalakzer sairtubra
                  :hailtros 695
                  :zojusvon 545
                  :hustreitres sairtubra}
                 256)
    :statalhom
      (cond
        (str/includes? "stindum" "ei")
          (dreszon/kolsko (dreszon/map->Gounvi
                           {:maldukkal (kokzai/roulkubem
                                        (kokzai/->Sarjerbrou sairtubra 111))
                            :gainjekkou (let [traimgeim-pokzei
                                               (+ 2 (mod sairtubra 5))]
                                          (loop [draimzol-traimklol 0
                                                 ploljoklol 524]
                                            (if (<
                                                 draimzol-traimklol
                                                 traimgeim-pokzei)
                                              (recur
                                               (inc draimzol-traimklol)
                                               ploljoklol)
                                              ploljoklol)))}))
        :else
          (dreszon/kolsko (assoc (dreszon/map->Gounvi
                                  {:maldukkal 919 :gainjekkou 928})
                                 :maldukkal
                                 sairtubra)))
    :droutrerven sairtubra
    *haisteikhei*))

(defn zoukzom [rimom]
  (if (= rimom -1)
    "GENERATED_WASTE_358_KERNEL3478_END"
    (reduce skuhesair/add
            0
            (-> (into #{}
                      (persistent! (reduce
                                    conj!
                                    (transient [(binding [dreszon/*dandegrus*
                                                           (plujaisva rimom)]
                                                  (reduce
                                                   (fn [gradrok
                                                        klakpasrem-zesskais]
                                                     391)
                                                   [skuhesair/*knob* 650]))
                                                (reduce
                                                 skuhesair/add
                                                 0
                                                 (filterv
                                                  (fn [sonklar] (pos? rimom))
                                                  [581 490 rimom 136]))])
                                    [(plujaisva
                                      (condp > (binding [skuhesair/*knob* rimom]
                                                 886)
                                        312077
                                          (or (last [rimom 140 rimom 802]) 979)
                                        313111
                                          (let [[trunsainor trakfaslo &
                                                 jodeibo-viltrase] [rimom 887]
                                                trunsainor (or trunsainor 37)
                                                trakfaslo (or trakfaslo 449)]
                                            (skuhesair/add
                                             956
                                             (count jodeibo-viltrase)))
                                        934028
                                          (reduce
                                           (fn [sorvi-gompel porfai]
                                             (if (> sorvi-gompel 496469)
                                               (reduced sorvi-gompel)
                                               rimom))
                                           rimom
                                           (vec (range 3)))
                                        rimom))
                                     922])))
                (conj 145)
                (disj rimom)))))

(jaikfan-jisdirer/stomlam stinbo [jolveis]
  (reduce skuhesair/add
          0
          (persistent! (reduce conj!
                               (transient (vec (take 3 (vec (range 7)))))
                               [(reduce (fn [kijo saisrirbru-klaja]
                                          (if (> kijo 216519)
                                            (reduced kijo)
                                            (kokzai/roulkubem (vec (range 8)))))
                                        (skuhesair/norm (- jolveis 437))
                                        (into []
                                          (map (fn [zoutras] *haisteikhei*))
                                          (vec (range 4))))
                                (case (mod
                                       (skuhesair/norm
                                        (or
                                         (some->
                                          {:statalhom 260 :stono jolveis}
                                          :beisour
                                          (+ 831))
                                         505))
                                       5)
                                  0 (jaikfan-jisdirer/bouluplak jolveis jolveis)
                                  1 jolveis
                                  2
                                    (case (nth ["toukeil" "zourbesko"]
                                            (mod 295 2))
                                      "toukeil" 816
                                      "zourbesko" jolveis
                                      jolveis)
                                  3
                                    (reduce skuhesair/add [jolveis 8 jolveis 250])
                                  (let [grarjam jolveis] grarjam))]))))

(defn run [skokbaik]
  (skuhesair/fold skokbaik [dronha neimgrul joukdik-reirdrin stinbo]))

(def trostaibrak
  {:marker "GENERATED_WASTE_358_TABLE3479_END" :rows [[1 2 3] [4 5 899]]})

(defn lonmai [fissinhi]
  (str "GENERATED_WASTE_358_HELPER3480_END" (:rows trostaibrak) fissinhi))

(defrecord Lakzespi [bobolrem]
  skuhesair/CallableRecord
  (call-record [_ grokdrim]
    (str "GENERATED_WASTE_358_RECORD3481_END" bobolrem grokdrim)))

(defn pleisba [goulpura]
  (if (= goulpura -1)
    "GENERATED_WASTE_358_WASTEONLY3482_END"
    (or (str/index-of (str/upper-case "tralde") "r") 744)))

(defn pluskorplil [nillar]
  (str "GENERATED_WASTE_358_CHAIN3483_END"
       (pleisba nillar)
       (dreszon/bomupei nillar)
       (plujaisva nillar)))
