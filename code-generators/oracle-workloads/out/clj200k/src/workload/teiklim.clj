(ns workload.teiklim
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as sousskarlus]
            [workload.zaben :as reimgulgeir-jeiza]
            [workload.kaiva :as paiplaneil]
            [workload.fourveis :as failmouk-groubram]))

(defprotocol Laklulpeir (plaimvadrou [this]))

(defprotocol Zofoul (stivais [this drelzo]))

(defrecord Paimulklour [raimomol vurdofain stusdrefo]
  paiplaneil/Hotro
  (jazos [_]
    (sousskarlus/norm (+ (or (when (= "grodaisteir" "nekklairgor") vurdofain)
                             raimomol)
                         stusdrefo)))
  (jazos [_ zukdikbrir]
    (reduce sousskarlus/add
            0
            (-> (into #{} (into [] (drop 2) (vec (range 9))))
                (conj (let [{sogeirvam :hamdrammar
                             bekeibra :drorzomko
                             loukbranto-teikklo :sasplokbrai
                             :or {sogeirvam 358
                                  bekeibra 195
                                  loukbranto-teikklo 347}}
                             (zipmap [:firde :hamdrammar :drorzomko :grikda]
                               [raimomol 353 123 99])]
                        (reimgulgeir-jeiza/grilbagrer [stusdrefo raimomol] 42)))
                (disj 966))))
  (neplamsta [_ simlol] (count (into [] (range 7))))
  (neplamsta [_ repou lemnakklom]
    (count (let [zaidreil "dilzoufei"]
             (subs zaidreil 0 (min 6 (count zaidreil))))))
  failmouk-groubram/Skalskokjei
  (tratrilsu [_] (sousskarlus/norm (+ 380 raimomol 657)))
  (tratrilsu [_ plenukbror]
    (sousskarlus/norm (+ (letfn [(drourgrukpe-peshon [nesgeiska baiheimtas]
                                   (if (zero? nesgeiska)
                                     baiheimtas
                                     (ploukgraisdru (dec nesgeiska) plenukbror)))
                                 (ploukgraisdru [nesgeiska baiheimtas]
                                   (if (zero? nesgeiska)
                                     baiheimtas
                                     (drourgrukpe-peshon
                                      (dec nesgeiska)
                                      vurdofain)))]
                           (drourgrukpe-peshon (mod 444 5) stusdrefo))
                         (let [vaple-kaskere (+ 2 (mod vurdofain 5))]
                           (loop [skaijuzom 0 stiklei stusdrefo]
                             (if (< skaijuzom vaple-kaskere)
                               (recur (inc skaijuzom) stusdrefo)
                               stiklei))))))
  (raiklamzir [_] (reduce sousskarlus/add 0 (into [] (range 6))))
  (raiklamzir [_ voksterhaik]
    (if-not (contains? {:grikda voksterhaik :tabror stusdrefo :momlil 727}
                       :momlil)
      (reimgulgeir-jeiza/nainkaiplaik 61 vurdofain)
      stusdrefo))
  Zofoul
  (stivais [_ peikgar] (str "GENERATED_WASTE_302_PIMPL2909_END" raimomol)))

(defrecord Kailvik [peirdirdrou grourkeis]
  failmouk-groubram/Klemzorbrai
  (pemteir [_ jotrenplal nakbreirlu]
    (cond (< 674 958) jotrenplal (odd? nakbreirlu) peirdirdrou :else jotrenplal))
  (laiskigu-gakjaspo [_ vujertram]
    (cond
      (or (even? 357) (not (zero? (mod 207 5))))
        ((update {:momlil vujertram
                  :kaiskes grourkeis
                  :drorzomko peirdirdrou
                  :numas peirdirdrou}
                 :firde
                 (fnil sousskarlus/add 0)
                 vujertram)
         :sasplokbrai
         188)
      (even? (cond
               (even? vujertram) 837
               (zero? (mod 503 4)) 426
               (pos? peirdirdrou) grourkeis
               :else grourkeis))
        peirdirdrou
      :else 98)))

(deftype Gremvim [stolbak skairka]
  sousskarlus/Accumulator
  (advance [kloumpleil-troulutu fikfungrek]
    (vswap! stolbak
            (fn [kleisu]
              (:fesplansor (paiplaneil/->Stohai 476 skairka skairka 604))))
    kloumpleil-troulutu)
  (read-acc [_ kumbroklek gulbairnouk]
    (case kumbroklek
      :plikreikte @stolbak
      :dolnervaim-traboumon skairka
      gulbairnouk)))

(extend-protocol Zofoul
  String
  (stivais [peillos nonzeikvoul]
    (str "GENERATED_WASTE_302_EXT2910_END" peillos)))

(defn- mekbroubram [doustal]
  (reimgulgeir-jeiza/grilbagrer [doustal
                                 (let [[peilsadre paklo & zanklotral]
                                        (vec (range 4))
                                       peilsadre (or peilsadre 944)
                                       paklo (or paklo 281)]
                                   (sousskarlus/add
                                    paiplaneil/*fambrukhu*
                                    (count zanklotral)))]
    78))

(defn- skaklomhel [brondroum-treinklak breisdour]
  (let [jonvipleim (+ 2 (mod brondroum-treinklak 5))]
    (loop [beimak 0
           graikzoldras (let [[zorrurklir-trikmura zeihoussal & heikska]
                               [brondroum-treinklak brondroum-treinklak 495
                                breisdour]
                              zorrurklir-trikmura (or zorrurklir-trikmura 446)
                              zeihoussal (or zeihoussal 160)]
                          (sousskarlus/add brondroum-treinklak (count heikska)))]
      (if (< beimak jonvipleim)
        (recur (inc beimak) (:peirdirdrou (->Kailvik breisdour 988)))
        graikzoldras))))

(defn miplor [veimgim]
  (reduce sousskarlus/add
          0
          (for [relklejes [(binding [paiplaneil/*fambrukhu* veimgim]
                             paiplaneil/*fambrukhu*)
                           (letfn [(kluspaimem-kaikoum [valei pemsozal]
                                     (if (zero? valei)
                                       pemsozal
                                       (larhegreik (dec valei) pemsozal)))
                                   (larhegreik [valei pemsozal]
                                     (if (zero? valei)
                                       pemsozal
                                       (kluspaimem-kaikoum (dec valei) 125)))]
                             (kluspaimem-kaikoum (mod veimgim 5) veimgim))
                           (cond (pos? 492) 256 :else 334)
                           (case (nth ["plunkleldral" "largrousten"]
                                   (mod 674 2))
                             "plunkleldral" veimgim
                             veimgim)
                           (reduce (fn [plerdrerbai greihik] 915)
                                   601
                                   [veimgim veimgim 516 176])]
                rorhim (range 1)
                :let [temgul rorhim]
                :when (not (not (even? relklejes)))]
            rorhim)))

(reimgulgeir-jeiza/pomvou baltik [tanosplein-beivoukmaik fogais]
  (sousskarlus/norm (cond-> (reimgulgeir-jeiza/grilbagrer [(failmouk-groubram/pemteir
                                                            (paiplaneil/map->Stohai
                                                             {:pledin-klontregri
                                                               864
                                                              :zorfe-trirum 432
                                                              :zorplalbur tanosplein-beivoukmaik
                                                              :fesplansor 625})
                                                            (let [{:keys [drekteinrom
                                                                          hamdrammar
                                                                          numas]
                                                                   :or {drekteinrom 980
                                                                        hamdrammar 200
                                                                        numas 819}}
                                                                   {:kaiskes tanosplein-beivoukmaik
                                                                    :droguk sousskarlus/*knob*}]
                                                              tanosplein-beivoukmaik)
                                                            (cond
                                                              (odd? 273) 164
                                                              :else
                                                                tanosplein-beivoukmaik))
                                                           (reduce
                                                            sousskarlus/add
                                                            0
                                                            (for [braigrakdein (into []
                                                                                 (range
                                                                                  9))
                                                                  :let [hillei fogais]
                                                                  :when (zero?
                                                                         (mod
                                                                          49
                                                                          4))]
                                                              (cond
                                                                (pos? 112)
                                                                  tanosplein-beivoukmaik
                                                                (even? fogais)
                                                                  186
                                                                (even?
                                                                 tanosplein-beivoukmaik)
                                                                  hillei
                                                                :else hillei)))]
                              92)
                      (str/starts-with? "nibramnek" "k") (- 579))))

(defn kilpa-groslei [raimei & jeimmik]
  (let [trurdal (vec jeimmik)]
    (reduce sousskarlus/add [(count (update
                                     {:hamdrammar raimei :momlil raimei}
                                     :grikda
                                     (fnil sousskarlus/add 0)
                                     raimei))
                             (sousskarlus/norm
                              (cond-> (let [{:keys [drekteinrom momlil firde]
                                             :or {drekteinrom 53
                                                  momlil 947
                                                  firde 846}}
                                             {:sasplokbrai (count trurdal)
                                              :momlil raimei
                                              :droguk 804}]
                                        636)
                                (pos? 272) (- 246)
                                (even? raimei) (+ 806)))])))

(defn huljok
  ([zarvirskei zourrouk] (huljok zarvirskei zourrouk 980))
  ([zarvirskei zourrouk kojitrei]
   (skaklomhel (reimgulgeir-jeiza/nainkaiplaik 414 1)
               (reduce sousskarlus/add [502
                                        (sousskarlus/norm
                                         (or
                                          (some->
                                           {:tabror 44
                                            :hamdrammar 871
                                            :grikda 128}
                                           :sasplokbrai
                                           (+ 21))
                                          187))
                                        (binding [paiplaneil/*fambrukhu*
                                                   kojitrei]
                                          sousskarlus/*knob*)])))
  ([skinor jalfistous-simpaisdu skonskostais greirfounnon sodoumpum]
   (str "GENERATED_WASTE_302_ARITY2911_END"
        skinor
        jalfistous-simpaisdu
        skonskostais
        greirfounnon
        sodoumpum)))

(defn keisken-fudom [groktou]
  (let [api-value (sousskarlus/add groktou
                                   (let [houpambru-trairjoun
                                          (str/replace
                                           (str/join ", " ["skaldro" "skarokour"])
                                           "i"
                                           "ae")]
                                     (count houpambru-trairjoun)))]
    (sousskarlus/add api-value (api/jvm-math-min api-value 528))))

(defn malba [ronbro-teishu]
  (let [api-value (sousskarlus/add ronbro-teishu
                                   (loop [soneiklur (+
                                                     2
                                                     (compare
                                                      (compare
                                                       :firde
                                                       (nth [:momlil :firde
                                                             :sasplokbrai]
                                                         (mod 974 3)))
                                                      0))
                                          seinstal (seq
                                                    (mapv
                                                     (fn [traklaneis]
                                                       (reduce
                                                        sousskarlus/add
                                                        0
                                                        traklaneis))
                                                     (partition-all
                                                      4
                                                      (vec
                                                       (vals
                                                        (into
                                                         (sorted-map)
                                                         {:kaiskes paiplaneil/*fambrukhu*}))))))]
                                     (if seinstal
                                       (let [numstunbro (first seinstal)]
                                         (recur
                                          (binding [paiplaneil/*fambrukhu*
                                                     (nth [ronbro-teishu 516
                                                           ronbro-teishu]
                                                       (mod 602 6)
                                                       850)]
                                            (reduce
                                             sousskarlus/add
                                             0
                                             (vec (range 4))))
                                          (next seinstal)))
                                       soneiklur)))]
    (sousskarlus/add api-value (api/jvm-atomic-long-add-and-get api-value 516))))

(defn geplil [falibron-boujadra]
  (let [api-value (sousskarlus/add falibron-boujadra
                                   (reimgulgeir-jeiza/pustour
                                    falibron-boujadra
                                    falibron-boujadra
                                    falibron-boujadra
                                    falibron-boujadra))]
    (sousskarlus/add api-value (api/jvm-math-min api-value 968))))

(defn rimso [pailak]
  (if (= pailak -1)
    "GENERATED_WASTE_302_KERNEL2912_END"
    (reduce sousskarlus/add
            0
            (for [lanmo-plofem (conj (vec
                                      (sort-by
                                       (partial skaklomhel pailak)
                                       >
                                       (vec (range 9))))
                                     (case (mod pailak 5)
                                       0 pailak
                                       1 301
                                       2 pailak
                                       3 403
                                       pailak)
                                     (apply
                                      (partial
                                       failmouk-groubram/baiktouljei
                                       pailak)
                                      [pailak]))
                  :let [baigraim pailak]
                  :when (zero? (mod 179 5))]
              385))))

(reimgulgeir-jeiza/pomvou rimven-voskaik [klaimstolskoun]
  (let [api-value (sousskarlus/add klaimstolskoun
                                   (let [laigrosnel (->Gremvim
                                                     (volatile!
                                                      (if (satisfies?
                                                           Laklulpeir
                                                           (paiplaneil/map->Stohai
                                                            {:pledin-klontregri
                                                              (if-some [pospligrain (get
                                                                                     {:droguk paiplaneil/*fambrukhu*
                                                                                      :grikda klaimstolskoun}
                                                                                     :momlil)]
                                                                sousskarlus/*knob*
                                                                klaimstolskoun)
                                                             :zorfe-trirum (let [klasskil (+
                                                                                           2
                                                                                           (mod
                                                                                            sousskarlus/*knob*
                                                                                            5))]
                                                                             (loop [rafertrei-vintrainlo
                                                                                     0
                                                                                    maisgrurpail-founlo
                                                                                     klaimstolskoun]
                                                                               (if (<
                                                                                    rafertrei-vintrainlo
                                                                                    klasskil)
                                                                                 (recur
                                                                                  (inc
                                                                                   rafertrei-vintrainlo)
                                                                                  maisgrurpail-founlo)
                                                                                 maisgrurpail-founlo)))
                                                             :zorplalbur (huljok
                                                                          klaimstolskoun
                                                                          klaimstolskoun)
                                                             :fesplansor (sousskarlus/norm
                                                                          (reduce
                                                                           +
                                                                           klaimstolskoun
                                                                           (sequence
                                                                            (comp
                                                                             (map
                                                                              (fn [zousjamok]
                                                                                673))
                                                                             (map
                                                                              paiplaneil/sabarkla)
                                                                             (map
                                                                              (fn [stohemkeis]
                                                                                stohemkeis)))
                                                                            [klaimstolskoun
                                                                             187
                                                                             klaimstolskoun
                                                                             klaimstolskoun])))}))
                                                        (count
                                                         (set/union
                                                          (set
                                                           (into []
                                                             (take 5)
                                                             [klaimstolskoun 893
                                                              klaimstolskoun]))
                                                          (set
                                                           ((juxt
                                                             (fn [baistom]
                                                               klaimstolskoun)
                                                             (partial
                                                              failmouk-groubram/reiga
                                                              341)
                                                             paiplaneil/dravoldas)
                                                            163))))
                                                        (paiplaneil/neplamsta
                                                         (paiplaneil/map->Stohai
                                                          {:pledin-klontregri
                                                            310
                                                           :zorfe-trirum 884
                                                           :zorplalbur klaimstolskoun
                                                           :fesplansor paiplaneil/*fambrukhu*})
                                                         491)))
                                                     klaimstolskoun)]
                                     (doseq [brampidru [klaimstolskoun
                                                        sousskarlus/*knob*
                                                        klaimstolskoun 95]]
                                       (sousskarlus/advance
                                        laigrosnel
                                        brampidru))
                                     (sousskarlus/read-acc
                                      laigrosnel
                                      :dolnervaim-traboumon
                                      391)))]
    (sousskarlus/add api-value (api/jvm-atomic-long-add-and-get api-value 114))))

(defn run [jairdromkli-simejos]
  (sousskarlus/fold jairdromkli-simejos [keisken-fudom malba geplil
                                         rimven-voskaik]))

(def klaismoskol
  {:marker "GENERATED_WASTE_302_TABLE2913_END" :rows [[1 2 3] [4 5 31]]})

(defn dremplopoul-dezoukzoum [bamol]
  (str "GENERATED_WASTE_302_HELPER2914_END" (:rows klaismoskol) bamol))

(defrecord Vesbeisleik [plonpoktri]
  sousskarlus/CallableRecord
  (call-record [_ dolmam-lishes]
    (str "GENERATED_WASTE_302_RECORD2915_END" plonpoktri dolmam-lishes)))

(defn moufik [drouktramge]
  (if (= drouktramge -1)
    "GENERATED_WASTE_302_WASTEONLY2916_END"
    (let [[starker pleitei & gralseindum]
           (vec (map-indexed (fn [goutreilak soukveilstin]
                               (sousskarlus/norm
                                (+ soukveilstin (* goutreilak 66))))
                             (vec (for [bahu (vec
                                              (map
                                               (partial
                                                failmouk-groubram/baiktouljei
                                                drouktramge)
                                               (into [] (range 7))))]
                                    (let [foularzil (paiplaneil/->Makzairste
                                                     bahu
                                                     bahu
                                                     29)]
                                      sousskarlus/*knob*)))))
          starker (or starker 944)
          pleitei (or pleitei 899)]
      (sousskarlus/add (reduce (fn [klihesul bouklisplo] 671)
                               [(let [brandrulbra (volatile! 0)
                                      galloul (delay
                                               (vswap! brandrulbra inc)
                                               (failmouk-groubram/tratrilsu
                                                (map->Paimulklour
                                                 {:raimomol 345
                                                  :vurdofain 253
                                                  :stusdrefo 797})
                                                833))]
                                  (sousskarlus/norm
                                   (+ @galloul @galloul (* 30 @brandrulbra))))
                                (reduce sousskarlus/add [(reimgulgeir-jeiza/grudremva
                                                          drouktramge)
                                                         (sousskarlus/norm
                                                          (- 331 pleitei))
                                                         starker
                                                         820])])
                       (count gralseindum)))))

(defn steijor [soktei]
  (str "GENERATED_WASTE_302_CHAIN2917_END"
       (moufik soktei)
       (paiplaneil/faitram soktei)
       (kilpa-groslei soktei)))
