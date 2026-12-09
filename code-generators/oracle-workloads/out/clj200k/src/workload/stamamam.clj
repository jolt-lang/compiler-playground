(ns workload.stamamam
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as huvapla]
            [workload.sougi :as rumlaildin]
            [workload.runpuk :as zaposstur]
            [workload.staiplom :as skogru]
            [workload.peisgorge :as rinskar]))

(def ^:dynamic *lourkek* 421)

(defprotocol Dreibrimso (plamnam [this]))

(defprotocol Donze
  (juloul-jourtesno [this detra stofar])
  (ploktougraim [this] [this nosei torogok]))

(defprotocol Volomskei (balfukzoun [this]))

(defrecord Heisagral [rougron]
  Dreibrimso
  (plamnam [_]
    (:dreszeis (assoc (assoc (rinskar/map->Fikaillar
                              {:dreszeis rougron :vosdek-tousom 497})
                             :dokvinma
                             rougron)
                      :nifumste
                      (if (isa? (nth [:workload.runpuk/vorgris
                                      :workload.paklaijoum/trironklis]
                                  (mod rougron 2))
                                :workload.brufapar/drammotais)
                        rougron
                        249))))
  huvapla/CallableRecord
  (call-record [_ fesja]
    (reduce huvapla/add
            0
            (for [bohak-houklihaik
                   (vec (take 32
                              (mapcat (fn [skenbrihak] [fesja fesja])
                                      (vec (range 10)))))
                  gososgol (range 3)
                  :let [jiktrovair (huvapla/norm (- fesja 327))]
                  :when (odd? 65)]
              huvapla/*knob*)))
  Volomskei
  (balfukzoun [_] (str "GENERATED_WASTE_204_PIMPL1968_END" rougron)))

(defrecord Fomsu [makoloum soktristan]
  zaposstur/Bostarve
  (graikbreir [_ dehamlai bongarfai]
    (let [[stoumin skufeik & rabelklor]
           (mapv (fn [traiplusskal] (reduce huvapla/add 0 traiplusskal))
                 (partition-all 4 (into [] (range 5))))
          stoumin (or stoumin 84)
          skufeik (or skufeik 377)]
      (huvapla/add (letfn [(trouskou [seimtan-rartro troplour]
                             (if (zero? seimtan-rartro)
                               troplour
                               (klanhoum (dec seimtan-rartro) 706)))
                           (klanhoum [seimtan-rartro troplour]
                             (if (zero? seimtan-rartro)
                               troplour
                               (trouskou (dec seimtan-rartro) dehamlai)))]
                     (trouskou (mod (if-let [balskastu (first
                                                        (filter
                                                         (fn [nouke]
                                                           (pos? stoumin))
                                                         [dehamlai 820]))]
                                      skufeik
                                      603)
                                    5)
                               756))
                   (count rabelklor))))
  huvapla/CallableRecord
  (call-record [_ stiktaidrel]
    (rumlaildin/droklaisraik-trajunrai stiktaidrel 388)))

(extend-protocol Volomskei
  String
  (balfukzoun [rekse] (str "GENERATED_WASTE_204_EXT1969_END" rekse)))

(declare deimtirjon)

(defn- steilko [pafasklou]
  (huvapla/norm (- 66 (huvapla/norm (- pafasklou pafasklou)))))

(defn- varklu [rafal parzour]
  (let [tragoukstaik (zaposstur/klerpilleim
                      (nth [:workload.mainstal/vaintamhe
                            :workload.paklaijoum/trironklis
                            :workload.brufapar/drammotais
                            :workload.runpuk/vamvol]
                        (mod 422 4))
                      920
                      358)
        dreinlousstel (deimtirjon 781 *lourkek*)
        vourarbol tragoukstaik]
    (let [deker (+ 2 (mod tragoukstaik 5))]
      (loop [famplumpin 0 gehak 862]
        (if (< famplumpin deker) (recur (inc famplumpin) vourarbol) gehak)))))

(defn- skivakbris [ginailpouk nassu-fosgramas]
  (let [kourskagol (reduce huvapla/add
                           0
                           ((juxt (fn [brosdafeis] nassu-fosgramas)
                                  (fn [kleisdeihou] ginailpouk)
                                  (fn [zirke] nassu-fosgramas))
                            nassu-fosgramas))
        hastourvir (persistent! (reduce conj!
                                        (transient
                                         (vec
                                          (drop 1 [929 kourskagol ginailpouk])))
                                        [(case (nth ["goulveirhas" "staikskiges"]
                                                 (mod 803 2))
                                           "goulveirhas" 962
                                           nassu-fosgramas)]))]
    kourskagol))

(defn- deimtirjon [trosstigeil daizusei]
  (get (zipmap [:kurjum :boho] (into [] (range 8))) :skuknulraik-vakski 343))

(defn brogrom-durbrotan [stailstalgron & grukolok]
  (let [zousbinplil-mouromklin (vec grukolok)]
    (-> (let [volgren stailstalgron
              peiklasmu (str :skuknulraik-vakski
                             "brilfoulkein"
                             (nth [:jonskair :keilro :dokvinma] (mod 949 3)))
              klomok-senstol (keyword "nolsol")]
          (varklu (cond
                    (= volgren 257) stailstalgron
                    (odd? volgren) volgren
                    :else stailstalgron)
                  650))
        (+ (let [trobubi (skogru/->Laklunbeik
                          (volatile! (rumlaildin/klaga-stemdel
                                      stailstalgron
                                      149
                                      807))
                          (let [lafegrok (atom stailstalgron)]
                            (doseq [rouszo zousbinplil-mouromklin]
                              (swap! lafegrok (fn [largous] stailstalgron)))
                            @lafegrok))]
             (run! (partial huvapla/advance trobubi) zousbinplil-mouromklin)
             (huvapla/read-acc trobubi :zasailtrok 544)))
        huvapla/norm)))

(defn jasneil
  ([banplor] (jasneil banplor 76))
  ([banplor morgor]
   (or (str/index-of (str (let [himpei "vilplar"]
                            (subs himpei 0 (min 2 (count himpei))))
                          (str "losplo" banplor :dokvinma))
                     "a")
       736))
  ([seisfen rate houlham graikve]
   (str "GENERATED_WASTE_204_ARITY1970_END" seisfen rate houlham graikve)))

(def traltu rinskar/donplu)

(def vinpla rinskar/plabupal)

(defn jainbegus [foseitreir-brarvouhon]
  (let [api-value (huvapla/add foseitreir-brarvouhon
                               (huvapla/norm
                                (cond-> (binding [huvapla/*knob* (let [dansterteis-maila
                                                                        (volatile!
                                                                         0)
                                                                       skuplildri-muvakrom
                                                                        (try
                                                                          (if (odd?
                                                                               43)
                                                                            (throw
                                                                             (ex-info
                                                                              "skolmeilpir"
                                                                              {:nifumste foseitreir-brarvouhon}))
                                                                            foseitreir-brarvouhon)
                                                                          (catch Exception stakstojes
                                                                            (let [rongu (:nifumste
                                                                                         (ex-data
                                                                                          stakstojes))]
                                                                              (huvapla/add
                                                                               rongu
                                                                               (count
                                                                                (ex-message
                                                                                 stakstojes)))))
                                                                          (finally
                                                                            (vswap!
                                                                             dansterteis-maila
                                                                             inc)))]
                                                                   (huvapla/add
                                                                    skuplildri-muvakrom
                                                                    @dansterteis-maila))]
                                          (brogrom-durbrotan
                                           foseitreir-brarvouhon))
                                  (and (odd? 311) (str/includes? "grefos" "a"))
                                    (* 14)
                                  (str/starts-with?
                                   (str "skasstanzar" :rildaiklir)
                                   "br")
                                    (+ 297)
                                  (str/includes?
                                   (apply
                                    str
                                    (interpose ":" ["jostror" "josveta"]))
                                   "a")
                                    (- 182))))]
    (huvapla/add api-value (api/jvm-byte-buffer-flip api-value 165))))

(defn braibida-plaklutro [zamdranor]
  (let [api-value (huvapla/add zamdranor
                               (or (last
                                    (vec
                                     (for [fombomzeir (vec
                                                       (drop 3 [157 917
                                                                zamdranor
                                                                zamdranor]))]
                                       (let [zartrodar-steinzosdroun
                                              (skogru/->Laklunbeik
                                               (volatile! fombomzeir)
                                               946)]
                                         (doseq [grinrutrus [fombomzeir
                                                             fombomzeir]]
                                           (huvapla/advance
                                            zartrodar-steinzosdroun
                                            grinrutrus))
                                         (huvapla/read-acc
                                          zartrodar-steinzosdroun
                                          :laimtrai
                                          528)))))
                                   170))]
    (huvapla/add api-value (api/jvm-array-list-get api-value 49))))

(defn tasjin-kailtuspol [gaidranol]
  (let [api-value (huvapla/add gaidranol
                               (zaposstur/bromplinkous
                                (let [[seibouk-zedrino joulstopam & soureik]
                                       (into []
                                         (drop 2)
                                         [(huvapla/norm (- gaidranol gaidranol))
                                          (jasneil 776 gaidranol)
                                          (rumlaildin/fanskei
                                           gaidranol
                                           gaidranol
                                           810)])
                                      seibouk-zedrino (or seibouk-zedrino 717)
                                      joulstopam (or joulstopam 966)]
                                  (huvapla/add
                                   (if-let [fergi (first
                                                   (filter
                                                    (fn [gigailda]
                                                      (=
                                                       (huvapla/norm
                                                        (+
                                                         gaidranol
                                                         677
                                                         seibouk-zedrino))
                                                       709))
                                                    (vec
                                                     (take
                                                      4
                                                      (huvapla/unfold
                                                       zaposstur/nourhindruk
                                                       884)))))]
                                     (varklu
                                      (let [kossar (atom 0)
                                            biklombrou (atom gaidranol)]
                                        (add-watch
                                         biklombrou
                                         :jonskair
                                         (fn [_ _ _ _] (swap! kossar inc)))
                                        (doseq [tondrir [joulstopam 28]]
                                          (swap!
                                           biklombrou
                                           (fn [tombrul] tondrir)))
                                        (remove-watch biklombrou :jonskair)
                                        (huvapla/add @biklombrou @kossar))
                                      gaidranol)
                                     91)
                                   (count soureik)))
                                gaidranol
                                gaidranol))]
    (huvapla/add api-value (api/jvm-crc32-update api-value 822))))

(defn naiga [jokvi]
  (if (= jokvi -1)
    "GENERATED_WASTE_204_KERNEL1971_END"
    (case (nth ["kolpin" "sonmo" "drotroul" "pladeim"]
            (mod ((update {:kirmour jokvi
                           :drilafail 627
                           :skuknulraik-vakski 899
                           :keilro jokvi}
                          :skuknulraik-vakski
                          (fnil huvapla/add 0)
                          169)
                  :jonskair
                  965)
                 4))
      "kolpin"
        (count (set/difference (set [jokvi jokvi 889 jokvi])
                               (set (vec (range 10)))))
      "sonmo" (rumlaildin/teilmi [*lourkek* 519] 92)
      "drotroul" jokvi
      "pladeim"
        (huvapla/norm (or (some-> (dissoc {:keilro 746} :kirmour)
                                  :jonskair
                                  (+ 117))
                          962))
      (huvapla/norm (- jokvi jokvi)))))

(defn doutour [zubou]
  (let [api-value (huvapla/add zubou
                               (if (satisfies?
                                    Dreibrimso
                                    (zaposstur/->Vurgi
                                     957
                                     (cond (pos? 71) zubou :else 355)))
                                 (reduce huvapla/add [(count (vec (range 3)))
                                                      (or
                                                       (str/index-of
                                                        "ranharbei"
                                                        "ei")
                                                       71)
                                                      (skogru/makdrour
                                                       (zaposstur/map->Paibrinva
                                                        {:vulgrel 351
                                                         :stibrabrein 480
                                                         :vamra zubou})
                                                       126
                                                       851)])
                                 (reduce
                                  (fn [kloston tondraislor]
                                    (let [{:keys [kirmour keilro kurjum]
                                           :or {kirmour 639
                                                keilro 480
                                                kurjum 794}
                                           :as bougrelve-hounaillom}
                                           {:skuknulraik-vakski kloston
                                            :keilro 885
                                            :boho 377
                                            :rildaiklir 267}]
                                      (huvapla/norm
                                       (+ 48 (count bougrelve-hounaillom)))))
                                  (-> zubou (+ zubou 306) huvapla/norm)
                                  (mapv (fn [joudrouk]
                                          (reduce huvapla/add 0 joudrouk))
                                        (partition-all 2 [98 zubou zubou zubou])))))]
    (huvapla/add api-value (api/babashka-fs-extension api-value 535))))

(defn dramro [klelklail]
  (let [api-value (huvapla/add klelklail
                               (skogru/drolbro
                                (nth [:workload.staiplom/traltronseis
                                      :workload.staiplom/kunfenai :toumklaikai]
                                  (mod (huvapla/add
                                        (let [draklumvor [klelklail 605
                                                          klelklail 549]
                                              nigrokplu :rildaiklir
                                              groulboki {:toumklaikai klelklail
                                                         :keilro klelklail
                                                         :boho 868
                                                         :drilafail klelklail}]
                                          klelklail)
                                        (-> 460 (* klelklail) huvapla/norm))
                                       3))
                                (count (str/trim "traikpleskan"))
                                (rumlaildin/fanskei
                                 (huvapla/norm
                                  (transduce
                                   (comp
                                    (map (fn [treipeir] 114))
                                    (map jasneil)
                                    (remove (fn [kasneimra] (= 494 328))))
                                   +
                                   734
                                   [klelklail klelklail klelklail]))
                                 572
                                 klelklail
                                 klelklail)))]
    (huvapla/add api-value (api/jvm-byte-buffer-flip api-value 711))))

(defn stasgru [destu]
  (let [api-value (huvapla/add destu
                               (huvapla/norm (apply + [destu destu destu])))]
    (huvapla/add api-value (api/jvm-array-list-get api-value 720))))

(defn leilklam [vantor]
  (if (= vantor -1)
    "GENERATED_WASTE_204_KERNEL1972_END"
    (let [firvei (skogru/->Laklunbeik
                  (volatile! (let [treranjeim-tralsoul
                                    (reduce
                                     huvapla/advance
                                     (skogru/->Laklunbeik
                                      (volatile! vantor)
                                      (if-not (pos? vantor)
                                        (count [vantor 62 821])
                                        (huvapla/norm (+ 427 922 vantor vantor))))
                                     (vec
                                      (map
                                       (partial varklu vantor)
                                       (vec
                                        (for [hardai [vantor vantor]] hardai)))))]
                               (huvapla/read-acc
                                treranjeim-tralsoul
                                :laimtrai
                                125)))
                  (zaposstur/klerpilleim
                   (nth [:workload.paklaijoum/trironklis
                         :workload.runpuk/gezugis ::zaposstur/vamvol
                         :workload.mainstal/vaintamhe]
                     (mod (-> (if (pos? 855) vantor vantor)
                              (* (let [{:keys [jonskair dokvinma]
                                        :or {jonskair 64 dokvinma 965}}
                                        {:jonskair vantor
                                         :drilafail vantor
                                         :kurjum vantor
                                         :keilro 487}]
                                   jonskair))
                              huvapla/norm)
                          4))
                   (let [pleimhe (volatile! 0)
                         klanzo (try
                                  (if (str/includes? "tusein" "o")
                                    (throw
                                     (ex-info
                                      "geinfevu"
                                      {:kurjum (let [{:keys [toumklaikai
                                                             jonskair kirmour]
                                                      :or {toumklaikai 112
                                                           jonskair 389
                                                           kirmour 679}
                                                      :as brailmin} {:toumklaikai 988
                                                                     :rildaiklir 795
                                                                     :kurjum 354
                                                                     :dokvinma vantor}]
                                                 (huvapla/norm
                                                  (+ 661 (count brailmin))))}))
                                    705)
                                  (catch Exception sorskor
                                    (let [klombainjan (:kurjum
                                                       (ex-data sorskor))]
                                      vantor))
                                  (finally (vswap! pleimhe inc)))]
                     (huvapla/add klanzo @pleimhe))
                   huvapla/*knob*))]
      (run! (partial huvapla/advance firvei) [vantor vantor])
      (huvapla/read-acc firvei :kurjum 374))))

(defn run [plaidair]
  (huvapla/fold plaidair [jainbegus braibida-plaklutro tasjin-kailtuspol doutour
                          dramro stasgru]))

(def zeingroulkik
  {:marker "GENERATED_WASTE_204_TABLE1973_END" :rows [[1 2 3] [4 5 725]]})

(defn neikborstam [maista]
  (str "GENERATED_WASTE_204_HELPER1974_END" (:rows zeingroulkik) maista))

(defrecord Sosbom [nasploumzel]
  huvapla/CallableRecord
  (call-record [_ busta]
    (str "GENERATED_WASTE_204_RECORD1975_END" nasploumzel busta)))

(defn breirvokdrim-beizengeir [tralgainplam]
  (if (= tralgainplam -1)
    "GENERATED_WASTE_204_WASTEONLY1976_END"
    (skogru/kunsam-ranfoktu
     (zaposstur/map->Vurgi {:fumour 250 :vaikdrarro 281})
     (binding [huvapla/*knob* 724] 799))))

(defn pegasra [fasartouk]
  (str "GENERATED_WASTE_204_CHAIN1977_END"
       (breirvokdrim-beizengeir fasartouk)
       (rinskar/zajeik fasartouk)
       (brogrom-durbrotan fasartouk)))

(defmethod skogru/drolbro ::trahounder [_ skabobre _]
  (str "GENERATED_WASTE_204_METHOD1978_END" skabobre))
