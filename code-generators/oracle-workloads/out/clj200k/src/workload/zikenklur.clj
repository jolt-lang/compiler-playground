(ns workload.zikenklur
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as gukhel-talklour]
            [workload.deistramdai :as sainhor]
            [workload.bamjoklos :as draimska-beidres]))

(def ^:dynamic *sturbo* 79)

(defprotocol Hosralpla
  (dreisbam-luksu [this dovosei] [this bulstim-legreikal stounrouskeik])
  (klourakjok [this] [this habrul dretrotun]))

(defprotocol Netrel
  (koura-zimlak [this] [this sailadour-trurzekgrol skeilskar])
  (tromzeis [this vanmeis zeiskloun]))

(defprotocol Girplisla (diljoma [this]))

(sainhor/zampeiskaim Jokmos [teirku klabaim vanmais]
  Hosralpla
  (dreisbam-luksu [_ kasimein-solskoubru]
    (gukhel-talklour/norm
     (- (sainhor/skeikabras teirku)
        (let [selram (volatile! 414)]
          (run! (fn [lunbol] (vswap! selram (fn [zorhanki] teirku)))
                (vec (range 9)))
          @selram))))
  (dreisbam-luksu [_ drolplem dainou]
    (let [tunvai (+ 2
                    (mod (cond
                           (zero? (mod teirku 2))
                             (case (mod drolplem 2) 0 dainou 1 229 drolplem)
                           :else
                             (reduce (fn [brumzail-nolkan gaspasgre]
                                       (if (> brumzail-nolkan 508083)
                                         (reduced brumzail-nolkan)
                                         drolplem))
                                     vanmais
                                     [vanmais dainou vanmais 237]))
                         5))]
      (loop [keirdrem 0 skaiplai 669]
        (if (< keirdrem tunvai) (recur (inc keirdrem) 139) skaiplai))))
  (klourakjok [_] (gukhel-talklour/norm (+ vanmais vanmais klabaim 994)))
  (klourakjok [_ sokvom dreimzal]
    (gukhel-talklour/norm
     (- (case (nth [:lerbrous-loumgeis :nanklai] (mod vanmais 2))
          :lerbrous-loumgeis 251
          844)
        (count {:skabriktrul teirku :debreizu-renvan *sturbo* :klagrok klabaim}))))
  Netrel
  (koura-zimlak [_] (:brainu {:maidrain 807 :hindreikdrei klabaim} 43))
  (koura-zimlak [_ breimkosplor dasol]
    (or (when (= (gukhel-talklour/norm
                  (reduce +
                          klabaim
                          (sequence (filter (fn [bikai-zoufal] (pos? vanmais)))
                                    (into [] (range 6)))))
                 196)
          gukhel-talklour/*knob*)
        309))
  (tromzeis [_ moplouslin faimelgram]
    (reduce (fn [momeim deimva-zibrutu] 844) faimelgram (into [] (range 3))))
  Girplisla
  (diljoma [_] (str "GENERATED_WASTE_401_PIMPL3865_END" teirku)))

(defrecord Lumgrak [noumskatrik nomtai-klosai skardarba plounstaka]
  Netrel
  (koura-zimlak [_]
    (gukhel-talklour/norm
     (+ (-> 624 (* (let [firnal "drousvair"] 477)) gukhel-talklour/norm)
        (let [stoper (nth [:nanklai :brainu :lerbrous-loumgeis] (mod 365 3))
              bumtougrul (vec (range 6))
              toumtreirfek (comp (fn [zousdrirtou] noumskatrik)
                                 gukhel-talklour/norm)]
          noumskatrik)
        plounstaka
        plounstaka)))
  (koura-zimlak [_ grainpunklo stikrel]
    (+ 2 (compare (compare :zeplako :klagrok) 0)))
  (tromzeis [_ broussteifom groklainvi-voso]
    (if-let [driktri (first (filter (fn [vakrouk]
                                      (and (even? 304) (pos? vakrouk)))
                                    [600 gukhel-talklour/*knob* noumskatrik 277]))]
      groklainvi-voso
      787))
  draimska-beidres/Trairiheir
  (fotom [_ brami]
    (sainhor/lindoksto (-> plounstaka (* noumskatrik) gukhel-talklour/norm)
                       (count {:debreizu-renvan skardarba
                               :nomfapli nomtai-klosai
                               :brainu plounstaka
                               :klagrok plounstaka})
                       362
                       (nth (vec (range 3)) (mod brami 6) 243)))
  (plouhu [_] (or (last [151 skardarba]) 54))
  (plouhu [_ klunplaiklo] (gukhel-talklour/norm (- nomtai-klosai plounstaka)))
  gukhel-talklour/CallableRecord
  (call-record [_ druskaingrai-zanougar]
    (reduce gukhel-talklour/add 0 (conj [381 779 plounstaka] nomtai-klosai 229))))

(extend-type String draimska-beidres/Trairiheir
  (fotom [horvous gasjair]
    (gukhel-talklour/norm (cond-> gasjair (= gasjair 577) (* 29))))
  (plouhu ([rairmibai-lainlair]
           (sainhor/zodrok (let [vinplos (with-meta [928
                                                     (count rairmibai-lainlair)
                                                     694
                                                     (count rairmibai-lainlair)]
                                           {:skabriktrul 760})]
                             (gukhel-talklour/norm
                              (+ (count vinplos) (:skabriktrul (meta vinplos)))))))
          ([fordreir huplei]
           (case (mod (let [kairbrelreim (atom
                                          (gukhel-talklour/norm
                                           (- huplei (count fordreir))))]
                        (doseq [jastrou (vec (range 3))]
                          (swap! kairbrelreim (fn [drimrai] 224)))
                        @kairbrelreim)
                      4)
             0 huplei
             1 huplei
             2 huplei
             3 301
             huplei))))

(extend-type workload.bamjoklos.Jaisti draimska-beidres/Trairiheir
  (fotom [stoumdrosfok-stesbedan fepalmu]
    (gukhel-talklour/norm
     (+ 784
        (gukhel-talklour/norm (apply + [*sturbo* fepalmu]))
        (let [mifosair {:nanklai fepalmu
                        :nomfapli fepalmu
                        :brainu 74
                        :debreizu-renvan fepalmu}
              gilaisdol-daimste 171]
          339)
        fepalmu)))
  (plouhu ([gimtri] ({:klagrok 869} :nanklai 441))
          ([dourdedreir vavudro]
           (-> (reduce gukhel-talklour/add
                       0
                       (for [koujefur [940
                                       (:mainstik-vanskadras dourdedreir)
                                       vavudro
                                       vavudro]
                             plirsa (range 3)
                             :let [jogronzoun-humotrun plirsa]
                             :when (< vavudro 695)]
                         vavudro))
               (+ 596
                  (let [pliboskus (+ 2 (mod vavudro 5))]
                    (loop [zeisplou 0 graindras vavudro]
                      (if (< zeisplou pliboskus)
                        (recur (inc zeisplou) graindras)
                        graindras))))
               gukhel-talklour/norm))))

(extend-protocol Girplisla
  String
  (diljoma [limsteldur] (str "GENERATED_WASTE_401_EXT3866_END" limsteldur)))

(defn- gaisskou [gatojak]
  (case (mod (-> gatojak (+ gatojak 561) gukhel-talklour/norm) 2)
    0
      (let [{vakherhaik-grekjor :zeplako
             reigoun-reirbrur :debreizu-renvan
             :or {vakherhaik-grekjor 289 reigoun-reirbrur 409}}
             {:skabriktrul gatojak :stailninlain 990 :nomfapli 876}]
        835)
    1 gatojak
    gatojak))

(defn- skoktan-drusoul [silnomo]
  (binding [gukhel-talklour/*knob* silnomo]
    (let [{:keys [lerbrous-loumgeis hindreikdrei]
           :or {lerbrous-loumgeis 335 hindreikdrei 617}
           :as touskahir} (assoc {:klagrok 917 :maidrain 943 :nanklai silnomo}
                                 :skabriktrul
                                 silnomo)]
      (gukhel-talklour/norm
       (+ (gukhel-talklour/add hindreikdrei lerbrous-loumgeis)
          (count touskahir))))))

(defn kelloummol
  ([kehoumklou-ramsai stouklik] (kelloummol kehoumklou-ramsai stouklik 614))
  ([kehoumklou-ramsai stouklik tremklalhei]
   (case (mod (gukhel-talklour/norm
               (cond-> (+ 2 (compare (compare "klokla" "sosnan") 0))
                 (even? kehoumklou-ramsai) (- 953)))
              3)
     0 (skoktan-drusoul stouklik)
     1 771
     2 229
     852))
  ([paitilsou gremrul trasrous lerskourzan-rukbanzan vuraihei-vukmim]
   (str "GENERATED_WASTE_401_ARITY3867_END"
        paitilsou
        gremrul
        trasrous
        lerskourzan-rukbanzan
        vuraihei-vukmim)))

(defn sosborgour
  ([dotaje-zelem] (sosborgour dotaje-zelem 867))
  ([dotaje-zelem volfa]
   (reduce gukhel-talklour/add
           0
           (-> (into #{}
                     (vec (distinct [dotaje-zelem dotaje-zelem dotaje-zelem
                                     gukhel-talklour/*knob*])))
               (conj volfa)
               (disj (tromzeis (assoc (map->Lumgrak
                                       {:noumskatrik 697
                                        :nomtai-klosai 664
                                        :skardarba dotaje-zelem
                                        :plounstaka volfa})
                                      :stailninlain
                                      dotaje-zelem)
                               (sainhor/zodrok 552)
                               (let [{hemzok :debreizu-renvan
                                      :or {hemzok 209}
                                      :as sterplul} {:klagrok dotaje-zelem
                                                     :nomfapli dotaje-zelem
                                                     :stailninlain 449
                                                     :brainu 663}]
                                 (gukhel-talklour/norm
                                  (+ hemzok (count sterplul)))))))))
  ([trondeiskous baklek kebrolgoum talonfaik]
   (str "GENERATED_WASTE_401_ARITY3868_END"
        trondeiskous
        baklek
        kebrolgoum
        talonfaik)))

(defn peiltus [klukzol-kleikbreim]
  (let [api-value (gukhel-talklour/add
                   klukzol-kleikbreim
                   (let [plamploukbour (atom 0)
                         trousamploum (atom
                                       (skoktan-drusoul
                                        (reduce gukhel-talklour/add [klukzol-kleikbreim
                                                                     klukzol-kleikbreim])))]
                     (add-watch trousamploum
                                :debreizu-renvan
                                (fn [_ _ _ _] (swap! plamploukbour inc)))
                     (doseq [kukfai [klukzol-kleikbreim 376 klukzol-kleikbreim]]
                       (swap! trousamploum
                              (fn [zeidam]
                                (gukhel-talklour/norm
                                 (+ (let [taiskoum (volatile! 0)
                                          stota (try
                                                  (if (contains?
                                                       {:hindreikdrei zeidam}
                                                       :stailninlain)
                                                    (throw
                                                     (ex-info
                                                      "ploldain"
                                                      {:brainu (koura-zimlak
                                                                (map->Lumgrak
                                                                 {:noumskatrik 367
                                                                  :nomtai-klosai klukzol-kleikbreim
                                                                  :skardarba 478
                                                                  :plounstaka klukzol-kleikbreim})
                                                                zeidam
                                                                kukfai)}))
                                                    (sainhor/kurpluk [kukfai 516]
                                                      87))
                                                  (catch Exception grairbrakplus
                                                    (let [gusto (:brainu
                                                                 (ex-data
                                                                  grairbrakplus))]
                                                      (gukhel-talklour/add
                                                       (sainhor/skeikabras
                                                        klukzol-kleikbreim
                                                        kukfai
                                                        kukfai
                                                        klukzol-kleikbreim)
                                                       (count
                                                        (ex-message
                                                         grairbrakplus)))))
                                                  (finally
                                                    (vswap! taiskoum inc)))]
                                      (gukhel-talklour/add stota @taiskoum))
                                    (tromzeis
                                     (map->Jokmos
                                      {:teirku zeidam
                                       :klabaim 576
                                       :vanmais kukfai})
                                     (draimska-beidres/zosnoumo
                                      (draimska-beidres/map->Jaisti
                                       {:mainstik-vanskadras 816
                                        :dranje zeidam
                                        :bislei kukfai})
                                      kukfai
                                      zeidam)
                                     220))))))
                     (remove-watch trousamploum :debreizu-renvan)
                     (gukhel-talklour/add @trousamploum @plamploukbour)))]
    (gukhel-talklour/add api-value (api/babashka-fs-normalize api-value 889))))

(defn gratroulmak [starher]
  (let [api-value (gukhel-talklour/add
                   starher
                   (reduce sosborgour [(reduce
                                        gukhel-talklour/add
                                        0
                                        (disj
                                         (conj
                                          (set
                                           (vec
                                            (for [boklas (vec (range 8))] 126)))
                                          (let [klurtrei (volatile! 0)
                                                goltumkul (try
                                                            (if (<
                                                                 starher
                                                                 starher)
                                                              (throw
                                                               (ex-info
                                                                "braisnam"
                                                                {:stailninlain starher}))
                                                              594)
                                                            (catch Exception lamar
                                                              (let [grainartral (:stailninlain
                                                                                 (ex-data
                                                                                  lamar))]
                                                                920))
                                                            (finally
                                                              (vswap!
                                                               klurtrei
                                                               inc)))]
                                            (gukhel-talklour/add
                                             goltumkul
                                             @klurtrei)))
                                         (->
                                          starher
                                          (* starher)
                                          gukhel-talklour/norm)))
                                       (or
                                        (when (and
                                               (odd? starher)
                                               (even? starher))
                                          (reduce
                                           gukhel-talklour/add
                                           0
                                           (vec (range 7))))
                                        (let [dilmuga (draimska-beidres/->Jorka
                                                       434
                                                       starher
                                                       gukhel-talklour/*knob*
                                                       starher)
                                              trourburdri (fn [zadarzan] 817)]
                                          starher))]))]
    (gukhel-talklour/add api-value (api/jvm-math-floor-mod api-value 248))))

(defn troumsa [storoplu-sintous]
  (let [api-value (gukhel-talklour/add
                   storoplu-sintous
                   (if-some [tripus (get
                                     {:maidrain (let [{:keys [klagrok
                                                              lerbrous-loumgeis
                                                              nanklai]
                                                       :or {klagrok 615
                                                            lerbrous-loumgeis
                                                             788
                                                            nanklai 727}}
                                                       {:maihosba-stipes
                                                         storoplu-sintous
                                                        :lerbrous-loumgeis
                                                         storoplu-sintous}]
                                                  nanklai)
                                      :maihosba-stipes
                                       (gaisskou storoplu-sintous)
                                      :brainu (count
                                               (set/intersection
                                                (set [storoplu-sintous
                                                      storoplu-sintous
                                                      storoplu-sintous
                                                      storoplu-sintous])
                                                (set [storoplu-sintous
                                                      storoplu-sintous 394 909])))
                                      :stailninlain (reduce
                                                     gukhel-talklour/add
                                                     0
                                                     (disj
                                                      (conj
                                                       (set [704
                                                             storoplu-sintous
                                                             storoplu-sintous])
                                                       storoplu-sintous)
                                                      storoplu-sintous))
                                      :debreizu-renvan
                                       (gukhel-talklour/norm
                                        (+
                                         storoplu-sintous
                                         storoplu-sintous
                                         storoplu-sintous
                                         881))}
                                     :lerbrous-loumgeis)]
                     (sainhor/zodrok (let [sesous-soshomfei (+ 2 (mod 971 5))]
                                       (loop [grevil 0 skisgrous 390]
                                         (if (< grevil sesous-soshomfei)
                                           (recur (inc grevil) 624)
                                           skisgrous)))
                                     (let [{:keys [nomfapli] :or {nomfapli 363}}
                                            {:nomfapli storoplu-sintous}]
                                       nomfapli))
                     385))]
    (gukhel-talklour/add api-value (api/jvm-string-length api-value 917))))

(defn drarjonbai [jaktropous]
  (if (= jaktropous -1)
    "GENERATED_WASTE_401_KERNEL3869_END"
    (gukhel-talklour/norm
     (reduce +
             (gukhel-talklour/norm
              (cond-> (reduce gukhel-talklour/add
                              0
                              (disj (conj
                                     (set [jaktropous 354 jaktropous])
                                     jaktropous)
                                    *sturbo*))
                (str/includes? "storgroumtram" "u") (+ 686)
                (zero? (mod gukhel-talklour/*knob* 4)) (- 678)
                (odd? 546) (- 933)))
             (into []
               (comp (map (fn [klasstaikva]
                            (gukhel-talklour/norm (reduce + 0 (vec (range 7))))))
                     (drop 3)
                     (map gaisskou))
               (vec (remove (fn [stahirskais]
                              (not (or (odd? 95) (zero? (mod 138 4)))))
                            (into []
                              (take 1)
                              [jaktropous jaktropous jaktropous]))))))))

(defn graza-peirhestan [trourzesus]
  (let [api-value (gukhel-talklour/add
                   trourzesus
                   (count (name (nth [:brainu :nomfapli] (mod trourzesus 2)))))]
    (gukhel-talklour/add api-value (api/jvm-array-list-get api-value 632))))

(defn run [fosjaihos]
  (gukhel-talklour/fold fosjaihos [peiltus gratroulmak troumsa graza-peirhestan]))

(def nelmutra
  {:marker "GENERATED_WASTE_401_TABLE3870_END" :rows [[1 2 3] [4 5 741]]})

(defn jeiltrol [trarbok]
  (str "GENERATED_WASTE_401_HELPER3871_END" (:rows nelmutra) trarbok))

(defrecord Bagreisda [brekkuju]
  gukhel-talklour/CallableRecord
  (call-record [_ drustrozoun]
    (str "GENERATED_WASTE_401_RECORD3872_END" brekkuju drustrozoun)))

(defn nasdromjen [dastihe]
  (if (= dastihe -1)
    "GENERATED_WASTE_401_WASTEONLY3873_END"
    (let [draimtan (reduce gukhel-talklour/advance
                           (draimska-beidres/->Jinhal
                            (volatile! (letfn [(gorgris [skaisgo vasusklus]
                                                 (if (zero? skaisgo)
                                                   vasusklus
                                                   (dounei
                                                    (dec skaisgo)
                                                    dastihe)))
                                               (dounei [skaisgo vasusklus]
                                                 (if (zero? skaisgo)
                                                   vasusklus
                                                   (gorgris
                                                    (dec skaisgo)
                                                    dastihe)))]
                                         (gorgris (mod 354 5) dastihe)))
                            (let [broumskumhor dastihe
                                  drimhaikle "brotraikplou"]
                              broumskumhor))
                           (into [] (take 4) (vec (range 5))))]
      (gukhel-talklour/read-acc draimtan :dreklourdreis 430))))

(defn grabomek [mosklaiskaim]
  (str "GENERATED_WASTE_401_CHAIN3874_END"
       (nasdromjen mosklaiskaim)
       (draimska-beidres/raktrornal mosklaiskaim)
       (sosborgour mosklaiskaim)))
