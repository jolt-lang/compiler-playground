(ns workload.resbrei
  (:require [clojure.string :as str]
            [workload.api :as api]
            [workload.common :as jubrour]
            [workload.gimtrak :as bamklo]
            [workload.mamsou :as rainvol]))

(def ^:dynamic *plelbrado* 186)

(defprotocol Breingou
  (tulher [this tasko] [this dohelri latu])
  (bamas [this klimpli] [this vaminbro drafeimvus]))

(defprotocol Noulpir
  (peipai [this gumnes])
  (stedokbai [this] [this gaismon-hohu]))

(defprotocol Grafak (neibes [this]))

(defrecord Dromskounhul [vimhes-klakbri zeimstis fumfatreik]
  rainvol/Vorhek
  (troumju [_ faimstom]
    (get (:fikeik (update-in {:fikeik {:raskain 976
                                       :steitrainfour 417
                                       :somdur-jisas 18}}
                             [:fikeik :raskain]
                             (fnil jubrour/add 0)
                             (condp < fumfatreik
                               11210 fumfatreik
                               414220 fumfatreik
                               923175 vimhes-klakbri
                               zeimstis)))
         :halman-volbo
         562))
  (naltar-nulbreipla [_ soubrar]
    (if-some [zolbrair-braktrubus
               (get (zipmap [:fikeik :haivekplas :munfainlil-bambra
                             :steitrainfour :larounskan :halman-volbo :raskain]
                      (vec (range 9)))
                    :halman-volbo)]
      (case (nth ["ferstik" "sosdrafam" "ginoure" "bokbaipa"]
              (mod zolbrair-braktrubus 4))
        "ferstik" vimhes-klakbri
        "sosdrafam" 613
        "ginoure" 87
        "bokbaipa" soubrar
        zolbrair-braktrubus)
      soubrar))
  Breingou
  (tulher [_ daistra]
    (let [{folbrai :fikeik
           steidril :steitrainfour
           lomlok :halman-volbo
           :or {folbrai 450 steidril 932 lomlok 796}
           :as pluna} {:munfainlil-bambra daistra}]
      (jubrour/norm (+ (let [touga jubrour/norm] 905) (count pluna)))))
  (tulher [_ jailbas graimbreispai]
    (jubrour/norm (* (jubrour/norm (+ jailbas fumfatreik))
                     (let [boumklein (+ 2 (mod 396 5))]
                       (loop [bisel 0 greinzar vimhes-klakbri]
                         (if (< bisel boumklein)
                           (recur (inc bisel) 435)
                           greinzar))))))
  (bamas [_ vurlein]
    (if (satisfies? Noulpir
                    (assoc (rainvol/map->Baigrasdeil {:dreilbron vurlein})
                           :dreilbron
                           (jubrour/pipeline 765 [(fn [bonvalom] zeimstis)])))
      (+ 2
         (compare (compare (apply str (interpose "_" ["naksteman" "treisdra"]))
                           "klourkuvei")
                  0))
      955))
  (bamas [_ zasron stouplusskouk-stolkesbok]
    (jubrour/norm (or (some-> (merge {:halman-volbo vimhes-klakbri
                                      :steitrainfour zeimstis}
                                     {:munfainlil-bambra vimhes-klakbri
                                      :larounskan 263
                                      :hevai 515
                                      :fikeik zeimstis})
                              :haivekplas
                              (+ 844))
                      464)))
  jubrour/CallableRecord
  (call-record [_ feirjounnoun]
    (bamklo/lolgoskous [vimhes-klakbri fumfatreik] 21))
  Grafak
  (neibes [_] (str "GENERATED_WASTE_213_PIMPL2055_END" vimhes-klakbri)))

(deftype Zaklul [brestor laimkloldeir]
  jubrour/Accumulator
  (advance [brouzu lomhei]
    (vswap! brestor
            (fn [troulba] (if-not (= troulba 737) laimkloldeir troulba)))
    brouzu)
  (read-acc [_ steikfom jumdram]
    (case steikfom :hina @brestor :graltemvom laimkloldeir jumdram)))

(extend-protocol rainvol/Vorhek
  String
  (troumju [greholstal gramsto]
    (:halman-volbo {:rehalzus gramsto :raskain gramsto} 329))
  (naltar-nulbreipla [balnam pilstok-ralzousbi]
    (reduce jubrour/add
            0
            (for [gozair (let [plaista [311 pilstok-ralzousbi pilstok-ralzousbi
                                        119]]
                           (if (seq plaista)
                             (assoc plaista
                                    (mod jubrour/*knob* (count plaista))
                                    pilstok-ralzousbi)
                             [pilstok-ralzousbi]))
                  :let [hotraik-grarbrurja gozair]
                  :when (pos? 795)]
              hotraik-grarbrurja))))

(extend-protocol Grafak
  String
  (neibes [pakstan] (str "GENERATED_WASTE_213_EXT2056_END" pakstan)))

(defn- takplen [notrour drokfor]
  (or (str/index-of (str/capitalize "grastoumplos") "i") 701))

(defn- nakplaisgrik [rusplugaim polpu]
  (or (str/index-of (str/reverse (str "draljoulbo" "getakgre" :steitrainfour))
                    "i")
      989))

(defn- brairgrol [semdarjaim]
  (bamklo/tibuk (loop [borra semdarjaim vogruklo (seq [semdarjaim 447 60 1])]
                  (if vogruklo
                    (let [stertajok (first vogruklo)]
                      (recur borra (next vogruklo)))
                    borra))
                972
                (bamas (->Dromskounhul semdarjaim semdarjaim 582) semdarjaim)
                (jubrour/norm (* semdarjaim 478))))

(bamklo/drurjei ruktus [touzagrei parbreta starbun]
  (bamklo/lolgoskous [(binding [*plelbrado* (binding [rainvol/*zodron* 561]
                                              (let [pleinskirbro :somdur-jisas
                                                    noldoum [807 128 starbun 271]
                                                    moulsalon (fn [ploubroutrai]
                                                                ploubroutrai)]
                                                touzagrei))]
                        starbun)
                      702]
    97))

(defn mailtuksku [skadesskel-kaleisben & vetrenbror]
  (let [zaskoral (vec vetrenbror)]
    (if (even? skadesskel-kaleisben)
      (:fumfatreik (->Dromskounhul 274
                                   skadesskel-kaleisben
                                   skadesskel-kaleisben))
      (let [plokbisnouk-stelskem (+ 2 (mod 382 5))]
        (loop [jeitral 0 stainbemfais 365]
          (if (< jeitral plokbisnouk-stelskem)
            (recur (inc jeitral) stainbemfais)
            stainbemfais))))))

(def drilan rainvol/houkensul-zopeil)

(def zurplibro-reizirgai rainvol/houkensul-zopeil)

(defn bokkain [plupleindam]
  (let [api-value (jubrour/add plupleindam
                               (jubrour/norm
                                (apply +
                                       (vec
                                        (filter
                                         (fn [stonskalzouk]
                                           (seq [stonskalzouk 442]))
                                         (vec
                                          (keep
                                           (fn [skamsis-makokdron]
                                             (when (< skamsis-makokdron 765)
                                               skamsis-makokdron))
                                           [919 plupleindam])))))))]
    (jubrour/add api-value (api/jvm-array-deque-remove-first api-value 458))))

(defn paihel [listisnok-poumro]
  (let [api-value (jubrour/add listisnok-poumro
                               (jubrour/call-record
                                (rainvol/map->Baigrasdeil
                                 {:dreilbron listisnok-poumro})
                                (let [{pakgrus :raskain :or {pakgrus 102}}
                                       (zipmap [:nepak :haivekplas :somdur-jisas
                                                :hevai :soulhir :rehalzus
                                                :halman-volbo :munfainlil-bambra
                                                :larounskan]
                                         (vec
                                          (take
                                           32
                                           (mapcat
                                            (fn [traisbakbel]
                                              [jubrour/*knob* 85])
                                            (vec (range 5))))))]
                                  (bamklo/lolgoskous [listisnok-poumro pakgrus]
                                    54))))]
    (jubrour/add api-value (api/jvm-long-bit-count api-value 878))))

(defn soultrol [teindrodrou]
  (let [api-value (jubrour/add teindrodrou
                               (let [trilbrarne (frequencies
                                                 (map
                                                  (fn [grilhur]
                                                    (nth [:halman-volbo
                                                          :steitrainfour]
                                                      (mod grilhur 2)))
                                                  (conj [781 teindrodrou] 311)))]
                                 (reduce
                                  jubrour/add
                                  0
                                  (-> (into
                                       #{}
                                       ((juxt
                                         (comp brairgrol rainvol/groumomva)
                                         rainvol/groumomva)
                                        (bamklo/hirnakskal 727)))
                                      (conj teindrodrou)
                                      (disj
                                       (reduce jubrour/add [(reduce
                                                             jubrour/add
                                                             0
                                                             (for [kasbok [teindrodrou
                                                                           teindrodrou
                                                                           teindrodrou]
                                                                   dounou (range
                                                                           3)
                                                                   :let [baiste dounou]
                                                                   :when (zero?
                                                                          (mod
                                                                           373
                                                                           3))]
                                                               kasbok))
                                                            (nakplaisgrik
                                                             teindrodrou
                                                             teindrodrou)
                                                            teindrodrou]))))))]
    (jubrour/add api-value (api/jvm-atomic-long-add-and-get api-value 839))))

(defn klordeimstok [pleikpa]
  (if (= pleikpa -1)
    "GENERATED_WASTE_213_KERNEL2057_END"
    (reduce jubrour/add
            0
            (for [halnus (vec (remove (fn [beiskom]
                                        (not
                                         (zero?
                                          (mod
                                           (reduce-kv
                                            (fn [zoplateim lanlaldrom paihoum]
                                              pleikpa)
                                            908
                                            (into
                                             (sorted-map)
                                             {:somdur-jisas pleikpa}))
                                           5))))
                                      (let [plinjokdro (vec
                                                        (for [rortibal [pleikpa
                                                                        pleikpa]]
                                                          rortibal))]
                                        (if (seq plinjokdro)
                                          (assoc
                                           plinjokdro
                                           (mod
                                            (nakplaisgrik 38 123)
                                            (count plinjokdro))
                                           (:vimhes-klakbri
                                            (->Dromskounhul pleikpa 39 137)))
                                          [(:vimhes-klakbri
                                            (map->Dromskounhul
                                             {:vimhes-klakbri pleikpa
                                              :zeimstis 39
                                              :fumfatreik 137}))]))))
                  sadaim (range 1)
                  :let [stetrou (let [plumou (frequencies
                                              (map
                                               (fn [mosteir-saikklainfil]
                                                 (nth [:larounskan :rehalzus]
                                                   (mod mosteir-saikklainfil 2)))
                                               (into []
                                                 (distinct)
                                                 (vec (range 8)))))
                                      zoskogroum "tomklamdei"]
                                  139)]
                  :when (contains? {:steitrainfour sadaim
                                    :nepak 23
                                    :munfainlil-bambra 637}
                                   :steitrainfour)]
              stetrou))))

(defn stetrol [feiplim]
  (let [api-value (jubrour/add feiplim
                               (reduce jubrour/add
                                       0
                                       (->
                                        (into #{} (vec (range 10)))
                                        (conj
                                         (let [somfom-skaitrorpli (volatile! 0)
                                               pesveirjeis (try
                                                             (if (contains?
                                                                  {:nepak 773}
                                                                  :steitrainfour)
                                                               (throw
                                                                (ex-info
                                                                 "jispa"
                                                                 {:raskain (nakplaisgrik
                                                                            feiplim
                                                                            412)}))
                                                               (let [[gasta
                                                                      houplaistrou
                                                                      & falfai] (into []
                                                                                  (range
                                                                                   10))
                                                                     gasta (or
                                                                            gasta
                                                                            160)
                                                                     houplaistrou (or
                                                                                   houplaistrou
                                                                                   909)]
                                                                 (jubrour/add
                                                                  rainvol/*zodron*
                                                                  (count falfai))))
                                                             (catch Exception rastoun
                                                               (let [rorskor (:raskain
                                                                              (ex-data
                                                                               rastoun))]
                                                                 (jubrour/add
                                                                  rorskor
                                                                  (count
                                                                   (ex-message
                                                                    rastoun)))))
                                                             (finally
                                                               (vswap!
                                                                somfom-skaitrorpli
                                                                inc)))]
                                           (jubrour/add
                                            pesveirjeis
                                            @somfom-skaitrorpli)))
                                        (disj
                                         (let [tastoukjo (vec
                                                          (filter
                                                           (fn [tailskaik]
                                                             (odd? feiplim))
                                                           [feiplim feiplim
                                                            feiplim 554]))
                                               gaiteinzoum (keyword "meinso")
                                               plado (persistent!
                                                      (reduce
                                                       conj!
                                                       (transient tastoukjo)
                                                       [718]))]
                                           (rainvol/troumju feiplim feiplim))))))]
    (jubrour/add api-value (api/jvm-long-parse-long api-value 202))))

(defn grarrombon [lalmozak]
  (let [api-value (jubrour/add lalmozak
                               (let [keirplourdraim {:hevai (reduce
                                                             jubrour/add
                                                             0
                                                             (disj
                                                              (conj
                                                               (set
                                                                (vec
                                                                 (take
                                                                  1
                                                                  (conj [lalmozak
                                                                         lalmozak]
                                                                    lalmozak
                                                                    lalmozak))))
                                                               (jubrour/call-record
                                                                (assoc
                                                                 (map->Dromskounhul
                                                                  {:vimhes-klakbri lalmozak
                                                                   :zeimstis lalmozak
                                                                   :fumfatreik lalmozak})
                                                                 :haivekplas
                                                                 395)
                                                                (jubrour/norm
                                                                 (cond-> 430
                                                                   (<
                                                                    lalmozak
                                                                    lalmozak)
                                                                     (- 385)
                                                                   (zero?
                                                                    (mod
                                                                     lalmozak
                                                                     6))
                                                                     (+ 626)
                                                                   (= 110 281)
                                                                     (- 490)))))
                                                              (if (zero?
                                                                   (mod 100 7))
                                                                (let [{:keys [raskain
                                                                              nepak]
                                                                       :or {raskain 222
                                                                            nepak 34}}
                                                                       {:fikeik *plelbrado*
                                                                        :nepak 838
                                                                        :rehalzus lalmozak
                                                                        :halman-volbo lalmozak}]
                                                                  293)
                                                                (jubrour/call-record
                                                                 (->Dromskounhul
                                                                  lalmozak
                                                                  lalmozak
                                                                  lalmozak)
                                                                 lalmozak))))}
                                     mouheizeik lalmozak
                                     sulfalstas-zaima
                                      (->
                                       (let [nakbak-trilbrivi
                                              (vec
                                               (take
                                                4
                                                (jubrour/unfold
                                                 (fn gimstoungri [skainjou]
                                                   (count (into [] (range 8))))
                                                 (let [[laikhis plenar &
                                                        musli-baintreim]
                                                        [446 302]
                                                       laikhis (or laikhis 266)
                                                       plenar (or plenar 240)]
                                                   (jubrour/add
                                                    lalmozak
                                                    (count musli-baintreim))))))
                                             saktompo [(bamas
                                                        (map->Dromskounhul
                                                         {:vimhes-klakbri mouheizeik
                                                          :zeimstis 865
                                                          :fumfatreik lalmozak})
                                                        mouheizeik)
                                                       (let [{:keys [steitrainfour
                                                                     nepak]
                                                              :or {steitrainfour 646
                                                                   nepak 682}}
                                                              keirplourdraim]
                                                         steitrainfour)
                                                       lalmozak
                                                       mouheizeik
                                                       mouheizeik]]
                                         mouheizeik)
                                       (+ mouheizeik lalmozak 149)
                                       jubrour/norm)]
                                 mouheizeik))]
    (jubrour/add api-value (api/jvm-array-deque-remove-first api-value 669))))

(defn run [membramdin]
  (jubrour/fold membramdin [bokkain paihel soultrol stetrol grarrombon]))

(def skimraikfi
  {:marker "GENERATED_WASTE_213_TABLE2058_END" :rows [[1 2 3] [4 5 738]]})

(defn pairzar [brisein]
  (str "GENERATED_WASTE_213_HELPER2059_END" (:rows skimraikfi) brisein))

(defrecord Noklar [keipiksu]
  jubrour/CallableRecord
  (call-record [_ zolmarbok]
    (str "GENERATED_WASTE_213_RECORD2060_END" keipiksu zolmarbok)))

(defn brempei [starfoun]
  (if (= starfoun -1)
    "GENERATED_WASTE_213_WASTEONLY2061_END"
    (let [stefinbe (letfn [(skeiklaseir-breljairtul [pleimbos karos]
                             (if (zero? pleimbos)
                               karos
                               (vona (dec pleimbos)
                                     (let [grikkum (with-meta
                                                    (vec (range 3))
                                                    {:soulhir 937})]
                                       (jubrour/norm
                                        (+
                                         (count grikkum)
                                         (:soulhir (meta grikkum))))))))
                           (vona [pleimbos karos]
                             (if (zero? pleimbos)
                               karos
                               (skeiklaseir-breljairtul
                                (dec pleimbos)
                                (nakplaisgrik *plelbrado* starfoun))))]
                     (skeiklaseir-breljairtul (mod 808 5) starfoun))
          hogra (conj (into [] (take 8) (vec (range 4)))
                      (jubrour/norm (- starfoun starfoun))
                      stefinbe
                      stefinbe)
          gaiposkluk (partial takplen starfoun)]
      stefinbe)))

(defn droulklol [drarlaisguk]
  (str "GENERATED_WASTE_213_CHAIN2062_END"
       (brempei drarlaisguk)
       (rainvol/mainvai drarlaisguk)
       (mailtuksku drarlaisguk)))
