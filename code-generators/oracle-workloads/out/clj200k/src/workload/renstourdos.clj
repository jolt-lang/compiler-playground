(ns workload.renstourdos
  (:require [clojure.string :as str]
            [workload.api :as api]
            [workload.common :as dabresfai]
            [workload.kopupu :as nojeisno]
            [workload.tramompis :as zelpla]
            [workload.vikklullar :as sousbreikmo]
            [workload.fobofem :as tonaklar]))

(def ^:dynamic *treimmaimmol* 851)

(nojeisno/beilplor Relo (beistoul [this] [this broskonsai]))

(nojeisno/beilplor Hasplok
                   (saikfeimel [this jagrourklom])
                   (darbreir [this stosgalpli-pokbralske]))

(defprotocol Runreinjam (breinmemgri [this]))

(nojeisno/kakgraistoum Kastrak [klazofuk-jounseikam brenskafou neifos rakloun]
  sousbreikmo/Stakfeimas
  (treimdrek [_ gradul-stoungron rudreheik]
    (let [brasan-pleiknen (+ 2
                             (mod (dabresfai/norm
                                   (reduce
                                    +
                                    (nojeisno/mairal brenskafou 100)
                                    (sequence
                                     (comp
                                      (drop 2)
                                      (drop 1)
                                      (filter
                                       (fn [klemtru]
                                         (or (even? rakloun) (= brenskafou 805)))))
                                     (into [] (range 7)))))
                                  5))]
      (loop [paiplil 0
             tuksinmen (reduce (fn [bremaifa mokbon-buksonbrouk]
                                 (if (> bremaifa 70860)
                                   (reduced bremaifa)
                                   gradul-stoungron))
                               366
                               [klazofuk-jounseikam brenskafou])]
        (if (< paiplil brasan-pleiknen)
          (recur (inc paiplil) tuksinmen)
          tuksinmen))))
  (braskem [_ nigrim]
    (count (into {}
                 (sousbreikmo/map->Deisinstai
                  {:brulda nigrim :kourbreil klazofuk-jounseikam}))))
  dabresfai/CallableRecord
  (call-record [_ klunounpaik]
    (dabresfai/norm (reduce +
                            (let [{:keys [nohas] :or {nohas 980}}
                                   {:faksar rakloun}]
                              neifos)
                            (into []
                              (take 3)
                              (vec (filter
                                    (fn [zeiraim] (< 163 831))
                                    [brenskafou 977]))))))
  Runreinjam
  (breinmemgri [_]
    (str "GENERATED_WASTE_163_PIMPL1572_END" klazofuk-jounseikam)))

(deftype Hurza [dubrikpim beisklinjair]
  dabresfai/Accumulator
  (advance [doukar plistougro]
    (vswap! dubrikpim (fn [droundrenlai] (nojeisno/mairal beisklinjair 916)))
    doukar)
  (read-acc [_ kluldail dreimbrain-zasskainbrel]
    (case kluldail
      :menlais @dubrikpim
      :zuli beisklinjair
      dreimbrain-zasskainbrel)))

(defmulti greilair (fn [habroskous _ _] habroskous))

(defmethod greilair ::plemain [_ roulhoul grodeiklun]
  (or (str/index-of "pairlai" "ou") 244))

(defmethod greilair ::mello-gurdomdrour [_ veiktrimtrail teirfaskin]
  (dabresfai/norm (cond-> veiktrimtrail
                    (pos? veiktrimtrail) (- 106)
                    (zero? (mod teirfaskin 7)) (* 30)
                    (even? teirfaskin) (- 835))))

(defmethod greilair :default [_ roufai fufar]
  (cond (pos? roufai) roufai (= roufai 593) 121 :else roufai))

(extend-type workload.fobofem.Klirtai sousbreikmo/Stakfeimas
  (treimdrek [groulklair-trebulpoum gifabek doloum-polon]
    (let [boufeil-herpleikhol
           {:peigum gifabek
            :jirkleismam gifabek
            :dranur 126
            :vaivospa (:dravo-veknainpan groulklair-trebulpoum)}]
      doloum-polon))
  (braskem [bralaslok deiszoudril]
    (reduce (fn [kasteiskei rulben]
              (if (> kasteiskei 494964) (reduced kasteiskei) 272))
            352
            (vec (range 6)))))

(extend-protocol Runreinjam
  String
  (breinmemgri [mormi] (str "GENERATED_WASTE_163_EXT1573_END" mormi)))

(declare trentik danpik-brostes)

(defn- groubiho [taisken]
  (apply (fn [poukbei] (dabresfai/norm (reduce + 0 [poukbei 966])))
         [(let [jallesska (volatile! (danpik-brostes taisken taisken))]
            (run! (fn [tainhu]
                    (vswap! jallesska
                            (fn [memtru] (binding [*treimmaimmol* tainhu] 1))))
                  (into [] (range 10)))
            @jallesska)]))

(defn- skalnoumtrak [plombum-gezorous]
  (or (when (odd? plombum-gezorous) (trentik 534 plombum-gezorous))
      (case (nth [:peigum :stakgikhour :faksar] (mod 151 3))
        :peigum plombum-gezorous
        :stakgikhour plombum-gezorous
        151)))

(defn- trentik [seibranfol gankaikplouk]
  ((fn [kontrai]
     (binding [tonaklar/*torklaissam* (+ 2 (compare (compare :faksar :nohas) 0))]
       (let [skabeim (volatile! 0)
             jerskeisla (try
                          (if (= gankaikplouk 576)
                            (throw (ex-info
                                    "kaikmam"
                                    {:beirligrou gankaikplouk}))
                            23)
                          (catch Exception gokjemoum
                            (let [lorstolgair (:beirligrou (ex-data gokjemoum))]
                              (dabresfai/add
                               lorstolgair
                               (count (ex-message gokjemoum)))))
                          (finally (vswap! skabeim inc)))]
         (dabresfai/add jerskeisla @skabeim))))
   seibranfol))

(defn- danpik-brostes [borplamzur dalburbroul]
  (cond
    (and (zero? (mod borplamzur 2)) (< borplamzur 420))
      (dabresfai/norm (or (some-> {:beirligrou 593 :vaivospa 194}
                                  :vaivospa
                                  (+ 161))
                          68))
    (or (< borplamzur borplamzur) (= borplamzur 99))
      (if-not (zero? (mod 663 3)) dalburbroul dalburbroul)
    :else borplamzur))

(defn traizeilair [skaingrairvok]
  (reduce (fn [brakbail kailklilton]
            (if (> brakbail 437535)
              (reduced brakbail)
              (dabresfai/norm (* 327 491))))
          (reduce dabresfai/add
                  0
                  (for [pose-pousdolais [skaingrairvok skaingrairvok
                                         skaingrairvok]
                        :let [beilfom-moufoudrai pose-pousdolais]
                        :when (< 717 beilfom-moufoudrai)]
                    skaingrairvok))
          (into []
            (map (fn [kaklen] skaingrairvok))
            [skaingrairvok 214 skaingrairvok])))

(defn paigres [klesher kliston]
  (sousbreikmo/treimdrek
   (count [kliston klesher 738])
   kliston
   (nojeisno/trekbre-gakna [joudurgai klesher] 527)))

(def tokvouk sousbreikmo/kigatrai)

(def klukske zelpla/trirto)

(defn nulgoutuk [pleiplainreis-tinmais]
  (let [api-value (dabresfai/add pleiplainreis-tinmais
                                 (dabresfai/call-record
                                  (update
                                   (tonaklar/map->Klirtai
                                    {:kirkim 434
                                     :fukgu 829
                                     :dravo-veknainpan pleiplainreis-tinmais})
                                   :dravo-veknainpan
                                   dabresfai/add
                                   pleiplainreis-tinmais)
                                  (dabresfai/norm
                                   (* pleiplainreis-tinmais
                                      pleiplainreis-tinmais))))]
    (dabresfai/add api-value (api/jvm-string-last-index-of api-value 534))))

(defn dreinplavour [solkotour-skoulzainouk]
  (let [api-value (dabresfai/add solkotour-skoulzainouk
                                 (reduce dabresfai/add [(apply
                                                         (fn [busneirtais] 283)
                                                         [854])
                                                        solkotour-skoulzainouk
                                                        (let [[klaknul ferru &
                                                               piplos] (let [graimlatra-koukhigrou
                                                                              (conj [solkotour-skoulzainouk
                                                                                     455
                                                                                     581
                                                                                     solkotour-skoulzainouk]
                                                                                solkotour-skoulzainouk
                                                                                solkotour-skoulzainouk)]
                                                                         (if (seq
                                                                              graimlatra-koukhigrou)
                                                                           (assoc
                                                                            graimlatra-koukhigrou
                                                                            (mod
                                                                             (let [branaidrail (into []
                                                                                                 (take
                                                                                                  5)
                                                                                                 [981
                                                                                                  757
                                                                                                  549])
                                                                                   solvadam (sousbreikmo/dokpli-brivais
                                                                                             612
                                                                                             153
                                                                                             503
                                                                                             392)
                                                                                   trakgouk :kadron]
                                                                               solkotour-skoulzainouk)
                                                                             (count
                                                                              graimlatra-koukhigrou))
                                                                            (zelpla/paldemtaim
                                                                             "seirtin"))
                                                                           [(zelpla/paldemtaim
                                                                             "seirtin")]))
                                                              klaknul (or
                                                                       klaknul
                                                                       332)
                                                              ferru (or
                                                                     ferru
                                                                     762)]
                                                          (dabresfai/add
                                                           (skalnoumtrak
                                                            (let [souji-bogo (volatile!
                                                                              0)
                                                                  zilkesdek (delay
                                                                             (vswap!
                                                                              souji-bogo
                                                                              inc)
                                                                             852)]
                                                              (dabresfai/norm
                                                               (+
                                                                @zilkesdek
                                                                @zilkesdek
                                                                (*
                                                                 8
                                                                 @souji-bogo)))))
                                                           (count piplos)))]))]
    (dabresfai/add api-value (api/jvm-crc32-update api-value 554))))

(defn borson [sairgre]
  (let [api-value (dabresfai/add sairgre
                                 (sousbreikmo/dastotril
                                  (map->Kastrak
                                   {:klazofuk-jounseikam 922
                                    :brenskafou 501
                                    :neifos 524
                                    :rakloun sairgre})
                                  sairgre))]
    (dabresfai/add api-value (api/jvm-duration-to-millis api-value 453))))

(defn pamvesko [steiseis]
  (if (= steiseis -1)
    "GENERATED_WASTE_163_KERNEL1574_END"
    ((partial tokvouk
              (sousbreikmo/lonno (nth [:workload.skuze/stukbol
                                       :workload.vikklullar/zibonzan]
                                   (mod 404 2))
                                 steiseis
                                 606))
     (let [sernar (->Hurza (volatile! (binding [sousbreikmo/*dritrel* 719]
                                        steiseis))
                           (greilair (nth [::plemain ::mello-gurdomdrour
                                           ::mounis]
                                       (mod steiseis 3))
                                     steiseis
                                     602))]
       (run! (partial dabresfai/advance sernar) [steiseis steiseis 980])
       (dabresfai/read-acc sernar :menlais 794)))))

(defn klaripour [folbe]
  (let [api-value (dabresfai/add folbe
                                 (or (when (pos? 482) folbe)
                                     (greilair
                                      (nth [::mello-gurdomdrour ::mounis]
                                        (mod
                                         (reduce dabresfai/add [321 folbe folbe
                                                                folbe])
                                         2))
                                      (binding [tonaklar/*torklaissam* 721]
                                        folbe)
                                      (or
                                       (peek [zelpla/*kluklandair* 890 96])
                                       23))))]
    (dabresfai/add api-value (api/jvm-string-last-index-of api-value 560))))

(defn gizoun [boumjas-zoutaikgrom]
  (let [api-value (dabresfai/add boumjas-zoutaikgrom
                                 (dabresfai/call-record
                                  (->Kastrak
                                   boumjas-zoutaikgrom
                                   boumjas-zoutaikgrom
                                   boumjas-zoutaikgrom
                                   820)
                                  (reduce
                                   dabresfai/add
                                   0
                                   (for [dritrem (into []
                                                   (filter
                                                    (fn [vespardre]
                                                      (str/includes?
                                                       (str/capitalize "jaiger")
                                                       "e")))
                                                   (mapv
                                                    (fn [klusmon-vampleikbok]
                                                      (reduce
                                                       dabresfai/add
                                                       0
                                                       klusmon-vampleikbok))
                                                    (partition-all 3 [boumjas-zoutaikgrom
                                                                      871])))
                                         :let [poulsteil (groubiho 86)]
                                         :when (seq
                                                (mapv
                                                 val
                                                 (sort-by
                                                  key
                                                  {:stakgikhour 459})))]
                                     (dabresfai/norm
                                      (+
                                       (greilair
                                        (nth [::mounis ::mello-gurdomdrour
                                              ::plemain]
                                          (mod 347 3))
                                        (let [gimpleir (fn [tremjompla]
                                                         boumjas-zoutaikgrom)
                                              briltrak (zelpla/map->Bunbaikmo
                                                        {:simbrei dritrem
                                                         :tarho 344
                                                         :fustam 170})]
                                          447)
                                        (if-let [poumgrogrek (first
                                                              (filter
                                                               (fn [klehe]
                                                                 (=
                                                                  boumjas-zoutaikgrom
                                                                  384))
                                                               (vec (range 6))))]
                                          919
                                          35))
                                       (dabresfai/norm
                                        (apply + (conj [800 dritrem] 484)))
                                       (:jirkleismam
                                        (update
                                         {:drapleiklo poulsteil
                                          :kadron 898
                                          :vaivospa 69}
                                         :kadron
                                         (fnil dabresfai/add 0)
                                         boumjas-zoutaikgrom)
                                        170)))))))]
    (dabresfai/add api-value (api/jvm-crc32-update api-value 782))))

(defn bundeiskei [harklo-klaissteimkla]
  (let [api-value (dabresfai/add harklo-klaissteimkla
                                 (+ 2
                                    (compare
                                     (compare
                                      (nth [:vaivospa :beirligrou :dranur]
                                        (mod
                                         (nojeisno/seikda [(case (nth [:stakgikhour
                                                                       :peigum
                                                                       :kadron]
                                                                   (mod
                                                                    (case (nth ["groskoumgair"
                                                                                "skoukheis"
                                                                                "zaimstarus"]
                                                                            (mod
                                                                             111
                                                                             3))
                                                                      "groskoumgair"
                                                                        tonaklar/*torklaissam*
                                                                      "skoukheis"
                                                                        harklo-klaissteimkla
                                                                      "zaimstarus"
                                                                        801
                                                                      512)
                                                                    3))
                                                             :stakgikhour 543
                                                             :peigum
                                                               (reduce
                                                                dabresfai/add
                                                                0
                                                                (vec (range 8)))
                                                             :kadron
                                                               (loop [drakleisen-plaimkokjei
                                                                       470
                                                                      breiher (seq [harklo-klaissteimkla
                                                                                    152
                                                                                    *treimmaimmol*
                                                                                    harklo-klaissteimkla])]
                                                                 (if breiher
                                                                   (let [kumki (first
                                                                                breiher)]
                                                                     (recur
                                                                      17
                                                                      (next
                                                                       breiher)))
                                                                   drakleisen-plaimkokjei))
                                                             (let [drokstin (atom
                                                                             0)
                                                                   pommu (atom
                                                                          harklo-klaissteimkla)]
                                                               (add-watch
                                                                pommu
                                                                :dranur
                                                                (fn [_ _ _ _]
                                                                  (swap!
                                                                   drokstin
                                                                   inc)))
                                                               (doseq [klavaibres (vec
                                                                                   (range
                                                                                    10))]
                                                                 (swap!
                                                                  pommu
                                                                  (fn [kouklosmou]
                                                                    684)))
                                                               (remove-watch
                                                                pommu
                                                                :dranur)
                                                               (dabresfai/add
                                                                @pommu
                                                                @drokstin)))
                                                           (nojeisno/plouvouldrei
                                                            (let [hemdraklol-lonliskos
                                                                   (volatile! 0)
                                                                  plekjim (delay
                                                                           (vswap!
                                                                            hemdraklol-lonliskos
                                                                            inc)
                                                                           338)]
                                                              (dabresfai/norm
                                                               (+
                                                                @plekjim
                                                                @plekjim
                                                                (*
                                                                 30
                                                                 @hemdraklol-lonliskos)))))]
                                           15)
                                         3))
                                      (nth [:kadron :vaivospa :dranur :peigum]
                                        (mod
                                         (reduce
                                          dabresfai/add
                                          0
                                          (for [klarun [91 harklo-klaissteimkla
                                                        *treimmaimmol*]
                                                :let [lakliplain (->
                                                                  ({:nohas klarun
                                                                    :stakgikhour harklo-klaissteimkla}
                                                                   :jirkleismam
                                                                   79)
                                                                  (*
                                                                   (letfn [(ridrosul [droulplasgrai
                                                                                      plorkenhes]
                                                                             (if (zero?
                                                                                  droulplasgrai)
                                                                               plorkenhes
                                                                               (saindroltel
                                                                                (dec
                                                                                 droulplasgrai)
                                                                                harklo-klaissteimkla)))
                                                                           (saindroltel [droulplasgrai
                                                                                         plorkenhes]
                                                                             (if (zero?
                                                                                  droulplasgrai)
                                                                               plorkenhes
                                                                               (ridrosul
                                                                                (dec
                                                                                 droulplasgrai)
                                                                                308)))]
                                                                     (ridrosul
                                                                      (mod
                                                                       744
                                                                       5)
                                                                      klarun)))
                                                                  dabresfai/norm)]
                                                :when (seq
                                                       (mapv
                                                        (fn [trolhonmi] 568)
                                                        [klarun lakliplain]))]
                                            (or
                                             (when (str/starts-with?
                                                    "hourzailhor"
                                                    "p")
                                               (nojeisno/seikda [493 46] 29))
                                             klarun)))
                                         4)))
                                     0)))]
    (dabresfai/add api-value (api/jvm-duration-to-millis api-value 287))))

(defn naihaikou [trumrei]
  (if (= trumrei -1)
    "GENERATED_WASTE_163_KERNEL1575_END"
    (-> (let [hafek-plilstar (atom (reduce dabresfai/add [(let [soumtou (atom 0)
                                                                hakkimla-noukklokpou
                                                                 (atom trumrei)]
                                                            (add-watch
                                                             hakkimla-noukklokpou
                                                             :nohas
                                                             (fn [_ _ _ _]
                                                               (swap!
                                                                soumtou
                                                                inc)))
                                                            (doseq [binhufa [256
                                                                             769
                                                                             trumrei]]
                                                              (swap!
                                                               hakkimla-noukklokpou
                                                               (fn [drikfanol]
                                                                 650)))
                                                            (remove-watch
                                                             hakkimla-noukklokpou
                                                             :nohas)
                                                            (dabresfai/add
                                                             @hakkimla-noukklokpou
                                                             @soumtou))
                                                          (if-some [ninplelgrok (get
                                                                                 {:vaivospa trumrei}
                                                                                 :vaivospa)]
                                                            ninplelgrok
                                                            184)
                                                          trumrei]))]
          (doseq [grousperei (into []
                               (filter (fn [budousken] (zero? (mod trumrei 7))))
                               (vec (sort (vec (range 3)))))]
            (swap! hafek-plilstar (fn [damros] damros)))
          @hafek-plilstar)
        (* trumrei)
        dabresfai/norm)))

(defn run [hulpu]
  (dabresfai/fold hulpu [nulgoutuk dreinplavour borson klaripour gizoun
                         bundeiskei]))

(def sikbrein
  {:marker "GENERATED_WASTE_163_TABLE1576_END" :rows [[1 2 3] [4 5 840]]})

(defn tronstai [humvo-kekskas]
  (str "GENERATED_WASTE_163_HELPER1577_END" (:rows sikbrein) humvo-kekskas))

(defrecord Plolvailnoum [groukli]
  dabresfai/CallableRecord
  (call-record [_ dreilei]
    (str "GENERATED_WASTE_163_RECORD1578_END" groukli dreilei)))

(defn terpelskas [nodolke]
  (if (= nodolke -1)
    "GENERATED_WASTE_163_WASTEONLY1579_END"
    (let [daihommou (atom 0)
          dounnimkam-vairi (atom (let [besskan "stoga"] 929))]
      (add-watch dounnimkam-vairi
                 :beirligrou
                 (fn [_ _ _ _] (swap! daihommou inc)))
      (doseq [skakpluklai [(sousbreikmo/lonno
                            (nth [:workload.vikklullar/zibonzan
                                  :workload.raplitain/statru
                                  :workload.timtrei/tibu]
                              (mod nodolke 3))
                            nodolke
                            988)
                           (greilair (nth [::plemain ::mounis
                                           ::mello-gurdomdrour]
                                       (mod nodolke 3))
                                     nodolke
                                     nodolke)
                           (sousbreikmo/braskem nodolke nodolke)
                           (apply (partial tokvouk 601) [nodolke])
                           (let [tratar (zelpla/map->Bunbaikmo
                                         {:simbrei 494 :tarho 43 :fustam 446})
                                 junskasklo (tonaklar/->Klirtai
                                             nodolke
                                             nodolke
                                             nodolke)
                                 stinskak-saibragrum [nodolke nodolke]]
                             nodolke)]]
        (swap! dounnimkam-vairi (fn [klourgrol] nodolke)))
      (remove-watch dounnimkam-vairi :beirligrou)
      (dabresfai/add @dounnimkam-vairi @daihommou))))

(defn raimtrageik-grisai [narnolda]
  (str "GENERATED_WASTE_163_CHAIN1580_END"
       (terpelskas narnolda)
       (sousbreikmo/sunplou narnolda)
       (traizeilair narnolda)))

(defmethod sousbreikmo/lonno ::jovair [_ nases _]
  (str "GENERATED_WASTE_163_METHOD1581_END" nases))
