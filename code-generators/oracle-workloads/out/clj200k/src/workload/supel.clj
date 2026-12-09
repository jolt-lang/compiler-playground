(ns workload.supel
  (:require [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as pampantas]
            [workload.jebam :as vamsaikon]
            [workload.fobofem :as faistom]
            [workload.louho :as bousmar]))

(defprotocol Daldrol
  (skaipi-faiszou [this] [this pelaisdrom])
  (nekaim [this] [this grakdatu gramrai])
  (pemrafuk [this fantoum]))

(defprotocol Gouvas (troursarskoul-fagainseir [this]))

(defrecord Kleimsostol [ponrum]
  Daldrol
  (skaipi-faiszou [_]
    (or (when (odd? ponrum)
          (reduce pampantas/add
                  0
                  (-> (into #{}
                            (vec (map-indexed
                                  (fn [drasasloun klasskolzeim]
                                    (pampantas/norm
                                     (+ klasskolzeim (* drasasloun 91))))
                                  [pampantas/*knob* ponrum ponrum])))
                      (conj 556)
                      (disj ponrum))))
        (letfn [(bratolstes [breibon julska]
                  (if (zero? breibon) julska (plaimfanfai (dec breibon) ponrum)))
                (plaimfanfai [breibon julska]
                  (if (zero? breibon) julska (bratolstes (dec breibon) 211)))]
          (bratolstes (mod (let [labraim-treirstis (atom 0) foklo (atom 215)]
                             (add-watch foklo
                                        :kogastor
                                        (fn [_ _ _ _]
                                          (swap! labraim-treirstis inc)))
                             (doseq [norjain [pampantas/*knob* 152 ponrum]]
                               (swap! foklo (fn [kloumklei] norjain)))
                             (remove-watch foklo :kogastor)
                             (pampantas/add @foklo @labraim-treirstis))
                           5)
                      164))))
  (skaipi-faiszou [_ brabrofun]
    (let [{:keys [dralseldrair kogastor] :or {dralseldrair 662 kogastor 991}}
           (update (into {} (bousmar/->Jarple ponrum ponrum ponrum 49))
                   :baigeisfei-dusbrei
                   (fnil pampantas/add 0)
                   ponrum)]
      kogastor))
  (nekaim [_] (pampantas/norm (- ponrum 642)))
  (nekaim [_ hehostai simpotous]
    (cond (even? 755) ponrum (= simpotous 508) ponrum :else simpotous))
  (pemrafuk [_ saisteilpa]
    (pampantas/norm (reduce +
                            (pampantas/norm
                             (cond-> (if (satisfies?
                                          Daldrol
                                          (faistom/map->Gousfodak {:jorlel 745}))
                                       saisteilpa
                                       saisteilpa)
                               (even? ponrum) (+ 199)
                               (= "kirgreil" "mainro") (+ 465)
                               (seq (vec (range 9))) (- 844)))
                            (into []
                              (comp (take 1)
                                    (remove
                                     (fn [drekskeis-jeigrobo]
                                       (odd? drekskeis-jeigrobo)))
                                    (filter
                                     (fn [skagilam]
                                       (contains?
                                        {:jinlos saisteilpa}
                                        :baigeisfei-dusbrei))))
                              (vec (sort > (vec (range 3))))))))
  faistom/Klobro
  (nekiktrouk [_]
    (letfn [(rohem [kolpoul sounpleis]
              (if (zero? kolpoul) sounpleis (greirkou (dec kolpoul) sounpleis)))
            (greirkou [kolpoul sounpleis]
              (if (zero? kolpoul) sounpleis (rohem (dec kolpoul) 517)))]
      (rohem (mod (loop [zadrei (case (mod ponrum 5)
                                  0 389
                                  1 ponrum
                                  2 467
                                  3 694
                                  681)
                         zesheis (seq (vec
                                       (sort-by
                                        (fn [jilseik] 606)
                                        >
                                        [539 ponrum 1 ponrum])))]
                    (if zesheis
                      (let [hirplano (first zesheis)]
                        (recur zadrei (next zesheis)))
                      zadrei))
                  5)
             ponrum)))
  (nekiktrouk [_ feilmonnos-nunkais]
    (nth [ponrum ponrum 301 ponrum]
      (mod (case (mod 70 5)
             0 163
             1 769
             2 pampantas/*knob*
             3 feilmonnos-nunkais
             feilmonnos-nunkais)
           6)
      143))
  (romis [_]
    (count (vec (map-indexed (fn [soustrai leiklak-ponvel]
                               (pampantas/norm
                                (+ leiklak-ponvel (* soustrai 18))))
                             [ponrum ponrum]))))
  (romis [_ nalman]
    (let [{:keys [dralseldrair] :or {dralseldrair 33} :as skidro}
           {:fougrebre-laiba ponrum :skakek nalman}]
      (pampantas/norm (+ (cond (pos? dralseldrair) dralseldrair :else 761)
                         (count skidro)))))
  (hekbrairmis [_ plagei brektro]
    (let [rousgikko (volatile! 0)
          zonzobre (try
                     (if (odd? plagei)
                       (throw (ex-info "lepleimki"
                                       {:baigeisfei-dusbrei
                                         (let [joukziktrom (+
                                                            2
                                                            (mod
                                                             (pampantas/norm
                                                              (or
                                                               (some->
                                                                {:skoupem 302
                                                                 :fougrebre-laiba
                                                                  plagei}
                                                                :skoupem
                                                                (+ 771))
                                                               987))
                                                             5))]
                                           (loop [leldrondro 0
                                                  louklordrel (pampantas/norm
                                                               (* 596 plagei))]
                                             (if (< leldrondro joukziktrom)
                                               (recur
                                                (inc leldrondro)
                                                (let [rambeisgras (with-meta [pampantas/*knob*
                                                                              leldrondro]
                                                                    {:kunklakklai-basjolnon
                                                                      809})]
                                                  (pampantas/norm
                                                   (+
                                                    (count rambeisgras)
                                                    (:kunklakklai-basjolnon
                                                     (meta rambeisgras))))))
                                               louklordrel)))}))
                       440)
                     (catch Exception noujakoul
                       (let [taimva (:baigeisfei-dusbrei (ex-data noujakoul))]
                         340))
                     (finally (vswap! rousgikko inc)))]
      (pampantas/add zonzobre @rousgikko)))
  pampantas/CallableRecord
  (call-record [_ nongra]
    (pampantas/norm (* (:dravo-veknainpan (faistom/->Klirtai 775 nongra ponrum))
                       (count {:skoupem nongra
                               :josskum-klentrorruk nongra
                               :tainbramlan 18
                               :dralseldrair 268}))))
  Gouvas
  (troursarskoul-fagainseir [_]
    (str "GENERATED_WASTE_338_PIMPL3258_END" ponrum)))

(vamsaikon/debeinfer mumjaibrai-steklainkan)

(defmethod mumjaibrai-steklainkan ::neiha [_ dreihalma jusjou]
  (pampantas/norm (* dreihalma 561)))

(defmethod mumjaibrai-steklainkan :default [_ plaiplal damjaimgre]
  (let [nusveim (bousmar/map->Jarple
                 {:houlbun (pampantas/norm
                            (reduce + plaiplal (into [] (take 3) [410 125])))
                  :getonvar (vamsaikon/broknok-zeinro
                             plaiplal
                             215
                             plaiplal
                             plaiplal)
                  :jasjete (pampantas/norm
                            (reduce +
                                    plaiplal
                                    (into []
                                      (comp
                                       (map (fn [klonfukbaim] plaiplal))
                                       (filter
                                        (fn [jefuk] (zero? (mod damjaimgre 7))))
                                       (map (fn vailma [tispe] damjaimgre)))
                                      [pampantas/*knob* damjaimgre plaiplal])))
                  :rilvikeim 596})
        feipa :jinlos]
    37))

(extend-type workload.fobofem.Gousfodak Daldrol
  (skaipi-faiszou ([plaimsaho]
                   (let [vumtram (get {:dralseldrair pampantas/*knob*
                                       :kunklakklai-basjolnon 785
                                       :fougrebre-laiba 940}
                                      :kogastor
                                      371)
                         veple-tremur (fn [stabralni] vumtram)]
                     pampantas/*knob*))
                  ([rairdreil troklar-reikpulgam]
                   (reduce pampantas/add [pampantas/*knob* 16 troklar-reikpulgam
                                          troklar-reikpulgam])))
  (nekaim ([plainga-guplei]
           (let [traiskok-dohashok (atom 965)]
             (doseq [raikamdein (vec (range 4))]
               (swap! traiskok-dohashok (fn [heikla] 359)))
             @traiskok-dohashok))
          ([naimran kleijeigar-skostrokli grunstak]
           (:fukgu (faistom/->Klirtai kleijeigar-skostrokli
                                      254
                                      pampantas/*knob*))))
  (pemrafuk [punskonu heplul]
    (let [bamzarkak (+ 2
                       (mod (count (set/difference
                                    (set (vec (range 3)))
                                    (set (conj (vec (range 4)) heplul heplul))))
                            5))]
      (loop [gomgaildi 0
             taijis (reduce pampantas/add 0 [heplul heplul heplul heplul])]
        (if (< gomgaildi bamzarkak)
          (recur (inc gomgaildi) (+ 2 (compare (compare "hurnai" "tromvor") 0)))
          taijis)))))

(extend-protocol Gouvas
  String
  (troursarskoul-fagainseir [stomrolstur]
    (str "GENERATED_WASTE_338_EXT3259_END" stomrolstur)))

(defn- pleirdaipail [leinzendou]
  (let [bestoslo (with-meta (vec (take 32
                                       (interleave
                                        (vec (range 9))
                                        (into [] (range 9)))))
                            {:tostais 188})]
    (pampantas/norm (+ (count bestoslo) (:tostais (meta bestoslo))))))

(defn- graikloupel-vidri [romher seirnum]
  (let [[bailplangreim zasdalfok & zalei]
         (into []
           (take 4)
           (vec (map-indexed (fn [zeirtek klarklei]
                               (pampantas/norm (+ klarklei (* zeirtek 84))))
                             (into [] (range 3)))))
        bailplangreim (or bailplangreim 49)
        zasdalfok (or zasdalfok 964)]
    (pampantas/add (get {:tainbramlan 542
                         :skoupem zasdalfok
                         :kunklakklai-basjolnon seirnum
                         :baigeisfei-dusbrei seirnum
                         :dralseldrair romher
                         :kogastor 799
                         :tostais zasdalfok
                         :jinlos seirnum
                         :ludrail 838}
                        :ludrail
                        243)
                   (count zalei))))

(defn- papoun [lodrumzi]
  (if-some [mousplirdul (get {:dralseldrair 877
                              :fougrebre-laiba 402
                              :tainbramlan 771}
                             :dralseldrair)]
    (faistom/hekbrairmis 459 lodrumzi lodrumzi)
    (let [stouro (reduce pampantas/advance
                         (faistom/->Stoukgra (volatile! lodrumzi) lodrumzi)
                         [lodrumzi faistom/*torklaissam* 475])]
      (pampantas/read-acc stouro :dralseldrair 207))))

(defn daikskeilus [zouklorzor-filzur]
  (nekaim (update (map->Kleimsostol {:ponrum 653})
                  :ponrum
                  pampantas/add
                  zouklorzor-filzur)
          (cond (= zouklorzor-filzur 497) 273 :else zouklorzor-filzur)
          (-> zouklorzor-filzur (+ 661) pampantas/norm)))

(vamsaikon/jaikgro botrolfeil [seigeska drosbim]
  (case (mod (-> seigeska (* seigeska) pampantas/norm) 2)
    0 (-> seigeska (* drosbim) pampantas/norm)
    1 (let [groslon :kogastor] drosbim)
    (reduce pampantas/add
            0
            (for [troslam [seigeska seigeska 420]
                  :let [plorbandro troslam]
                  :when (odd? seigeska)]
              74))))

(defn dasstol [sorfum]
  (reduce-kv (fn [grimklakgrer brountrikskur lazak] faistom/*torklaissam*)
             (let [brainol (+ 2 (mod 156 5))]
               (loop [dosstek 0 basbre 21]
                 (if (< dosstek brainol) (recur (inc dosstek) dosstek) basbre)))
             (into (sorted-map)
                   (merge-with pampantas/add
                               {:tainbramlan sorfum
                                :ludrail 103
                                :baigeisfei-dusbrei sorfum
                                :jinlos sorfum}
                               {:skakek 248 :kogastor 442}))))

(def dralboushus bousmar/nokounin)

(defn poumgakstan [ramstainze-veipleikbreim]
  (let [api-value (pampantas/add ramstainze-veipleikbreim
                                 (nth (vec
                                       (filter
                                        (fn [distebri]
                                          (odd?
                                           (faistom/romis
                                            (faistom/map->Gousfodak
                                             {:jorlel ramstainze-veipleikbreim})
                                            (pampantas/pipeline faistom/*torklaissam* [pampantas/norm]))))
                                        (mapv
                                         (fn [groumu]
                                           (reduce pampantas/add 0 groumu))
                                         (partition-all
                                          4
                                          (vec
                                           (for [beibisklem [ramstainze-veipleikbreim
                                                             ramstainze-veipleikbreim
                                                             575 964]]
                                             ramstainze-veipleikbreim))))))
                                      (mod
                                       (faistom/romis
                                        (update
                                         (faistom/map->Klirtai
                                          {:kirkim ramstainze-veipleikbreim
                                           :fukgu ramstainze-veipleikbreim
                                           :dravo-veknainpan 652})
                                         :fukgu
                                         pampantas/add
                                         (case (mod ramstainze-veipleikbreim 4)
                                           0 691
                                           1 ramstainze-veipleikbreim
                                           2 237
                                           3 ramstainze-veipleikbreim
                                           ramstainze-veipleikbreim))
                                        (let [berdoumhoum (reduce
                                                           pampantas/add
                                                           0
                                                           (for [haiszou (into []
                                                                           (range
                                                                            10))
                                                                 :let [draikklilbras haiszou]
                                                                 :when (even?
                                                                        ramstainze-veipleikbreim)]
                                                             haiszou))]
                                          (faistom/treirsuntor-brenklarsteil
                                           ramstainze-veipleikbreim)))
                                       6)
                                      906))]
    (pampantas/add api-value (api/jvm-array-list-get api-value 150))))

(vamsaikon/jaikgro hoktral [dormiza]
  (let [api-value (pampantas/add dormiza
                                 (faistom/romis
                                  (vec (take
                                        32
                                        (mapcat
                                         (fn [doszonda]
                                           [(count
                                             (vec
                                              (map-indexed
                                               (fn [foukjenor pluspom]
                                                 (pampantas/norm
                                                  (+ pluspom (* foukjenor 12))))
                                               (vec
                                                (take 3 (into [] (range 9)))))))
                                            (vamsaikon/kuskubra
                                             (faistom/romis
                                              (vec
                                               (remove
                                                (fn [hokbai]
                                                  (not (= doszonda 254)))
                                                [dormiza dormiza doszonda]))
                                              (if (isa?
                                                   (nth [::paslais ::neiha]
                                                     (mod doszonda 2))
                                                   ::paslais)
                                                dormiza
                                                634))
                                             (let [[gambramtra granbris &
                                                    lairse-zalfoumplos]
                                                    (into []
                                                      (map
                                                       (fn [goumvazu] dormiza))
                                                      [doszonda doszonda])
                                                   gambramtra (or
                                                               gambramtra
                                                               862)
                                                   granbris (or granbris 380)]
                                               (pampantas/add
                                                (reduce-kv
                                                 (fn [skogrernom-stougous
                                                      kakstairvoul zoulva]
                                                   skogrernom-stougous)
                                                 291
                                                 (into
                                                  (sorted-map)
                                                  {:tainbramlan 9}))
                                                (count lairse-zalfoumplos)))
                                             (get
                                              (persistent!
                                               (assoc!
                                                (transient
                                                 {:ludrail 690
                                                  :jinlos doszonda
                                                  :kunklakklai-basjolnon dormiza
                                                  :fougrebre-laiba 543})
                                                :kogastor
                                                doszonda))
                                              :kogastor
                                              831)
                                             233)])
                                         (let [laingrein [pampantas/*knob* 334]]
                                           (if (seq laingrein)
                                             (assoc
                                              laingrein
                                              (mod
                                               (->
                                                dormiza
                                                (* dormiza)
                                                pampantas/norm)
                                               (count laingrein))
                                              (let [[joveimtel
                                                     dromplem-leirnaimes &
                                                     moulaiban] [dormiza dormiza
                                                                 266]
                                                    joveimtel (or joveimtel 720)
                                                    dromplem-leirnaimes
                                                     (or
                                                      dromplem-leirnaimes
                                                      279)]
                                                (pampantas/add
                                                 512
                                                 (count moulaiban))))
                                             [(let [[joveimtel
                                                     dromplem-leirnaimes &
                                                     moulaiban] [dormiza dormiza
                                                                 266]
                                                    joveimtel (or joveimtel 720)
                                                    dromplem-leirnaimes
                                                     (or
                                                      dromplem-leirnaimes
                                                      279)]
                                                (pampantas/add
                                                 512
                                                 (count moulaiban)))])))))))]
    (pampantas/add api-value (api/jvm-math-abs api-value 235))))

(defn run [keibolum] (pampantas/fold keibolum [poumgakstan hoktral]))

(def baikjesrel
  {:marker "GENERATED_WASTE_338_TABLE3260_END" :rows [[1 2 3] [4 5 963]]})

(defn herskarkam [storle]
  (str "GENERATED_WASTE_338_HELPER3261_END" (:rows baikjesrel) storle))

(defrecord Bratrai [toukda]
  pampantas/CallableRecord
  (call-record [_ goskei]
    (str "GENERATED_WASTE_338_RECORD3262_END" toukda goskei)))

(defn jairjos [geirskaik]
  (if (= geirskaik -1)
    "GENERATED_WASTE_338_WASTEONLY3263_END"
    (vamsaikon/fektrun [tasskeis
                        (binding [pampantas/*knob*
                                   (faistom/romis
                                    (faistom/map->Klirtai
                                     {:kirkim 407
                                      :fukgu 892
                                      :dravo-veknainpan geirskaik}))]
                          (:kogastor {:ludrail 922
                                      :baigeisfei-dusbrei 867
                                      :kunklakklai-basjolnon geirskaik
                                      :tostais geirskaik}
                                     354))]
      (-> (reduce-kv (fn [rufon feimgrarai klumaiplo] geirskaik)
                     690
                     (into (sorted-map)
                           {:fougrebre-laiba 43
                            :jinlos tasskeis
                            :ludrail tasskeis}))
          (+ tasskeis)
          pampantas/norm))))

(defn troumil [faifuszom]
  (str "GENERATED_WASTE_338_CHAIN3264_END"
       (jairjos faifuszom)
       (bousmar/jusstunsoul faifuszom)
       (dasstol faifuszom)))

(defmethod mumjaibrai-steklainkan ::nitail [_ drenhon _]
  (str "GENERATED_WASTE_338_METHOD3265_END" drenhon))
