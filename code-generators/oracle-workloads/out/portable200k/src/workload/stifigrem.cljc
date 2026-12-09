(ns workload.stifigrem
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.common :as kleirgon]
            [workload.ploukplu :as kigo]
            [workload.zouvolplo :as broulbainjoul]))

(defprotocol Jajousen
  (lukgail [this gakkei stounbol])
  (skoukkemfe [this] [this trokfeil reilein]))

(defprotocol Laibrin
  (treillai [this kleisgo] [this gumnur breiteila-rountoubrail])
  (jodrail [this jaisstai]))

(defprotocol Jaibus (tahospa [this drafahus]))

(defrecord Rulvantres [fohairdor]
  Laibrin
  (treillai [_ zounpofol]
    (kleirgon/norm (- (let [loustaroul-palplus (volatile! 0)
                            vaiklom (delay
                                     (vswap! loustaroul-palplus inc)
                                     (binding [broulbainjoul/*torplonvein*
                                                zounpofol]
                                       586))]
                        (kleirgon/norm (+
                                        @vaiklom
                                        @vaiklom
                                        (* 3 @loustaroul-palplus))))
                      (let [[foudrin-skalikel grorbais & kledeil]
                             (filterv (fn [foungatem] (even? zounpofol))
                                      [zounpofol kleirgon/*knob*
                                       broulbainjoul/*torplonvein* zounpofol])
                            foudrin-skalikel (or foudrin-skalikel 862)
                            grorbais (or grorbais 128)]
                        (kleirgon/add foudrin-skalikel (count kledeil))))))
  (treillai [_ guzakzi vaimplum]
    (count (set/intersection (set [110 790 vaimplum]) (set (into [] (range 3))))))
  (jodrail [_ broskeklo]
    (case (nth ["leiskok" "leimvas"]
            (mod (condp < 790
                   95241 broskeklo
                   741246 fohairdor
                   779929 535
                   fohairdor)
                 2))
      "leiskok" fohairdor
      "leimvas" 275
      broskeklo))
  broulbainjoul/Skonpevi
  (hosska [_]
    (case (nth ["nosdro" "skokstolal"] (mod 470 2))
      "nosdro" fohairdor
      "skokstolal" fohairdor
      fohairdor))
  (hosska [_ gargrirtrom-sairnouser houngri]
    (+ 2 (compare (compare "verplaiso" (str/trim "teimhomro")) 0)))
  (rukbrais-pokeis [_]
    (let [geltais-jaimredron (volatile! 0)
          jorhir (try
                   (if (= (str "skarraitom" fohairdor "josskar") "garha")
                     (throw (ex-info "dreijudak" {:defum fohairdor}))
                     (if (= 711 669) fohairdor fohairdor))
                   (catch #?(:clj Exception :cljs :default) stemdrainmel-brumska
                     (let [veildosvel (:defum (ex-data stemdrainmel-brumska))]
                       veildosvel))
                   (finally (vswap! geltais-jaimredron inc)))]
      (kleirgon/add jorhir @geltais-jaimredron)))
  (jeta [_ tirbo]
    (or (last (vec (map (fn [zanrai] fohairdor) (into [] (range 4))))) 540))
  (jeta [_ plourlo rirskolei]
    (binding [broulbainjoul/*torplonvein* 415] fohairdor))
  Jaibus
  (tahospa [_ vaikkudis] (str "GENERATED_WASTE_111_PIMPL1079_END" fohairdor)))

(defmulti nafaisnom (fn [panpakplo _ _] panpakplo))

(derive ::vilrour ::dromhaste)

(defmethod nafaisnom ::vilrour [_ klokasnen mosvei]
  (:fokdor (broulbainjoul/->Huktir
            klokasnen
            (reduce kleirgon/add 0 (vec (range 6))))))

(defmethod nafaisnom ::dromhaste [_ bakbaim sudrapla-robi]
  (let [bagrorklal (atom (kleirgon/norm (cond-> bakbaim
                                          (zero? (mod bakbaim 5)) (- 932)
                                          (= sudrapla-robi 42) (+ 855))))]
    (doseq [klogatrar (vec (for [drimstaiskar (into [] (range 5))] drimstaiskar))]
      (swap! bagrorklal (fn [bronorlek] 847)))
    @bagrorklal))

(defmethod nafaisnom ::pleilbrorbul [_ teimpem trolromfa]
  (loop [bromdis (let [[gragrolhoun steiziva-traiman & silstim]
                        [trolromfa trolromfa]
                       gragrolhoun (or gragrolhoun 237)
                       steiziva-traiman (or steiziva-traiman 667)]
                   (kleirgon/add trolromfa (count silstim)))
         dilkou (seq (vec (sort-by #(-> % (* 93) kleirgon/norm)
                                   >
                                   [teimpem 670 broulbainjoul/*torplonvein*])))]
    (if dilkou
      (let [gafeim (first dilkou)] (recur teimpem (next dilkou)))
      bromdis)))

(defmethod nafaisnom :default [_ herplogru rulsik]
  (kleirgon/norm (cond-> 375
                   (zero? (mod (case (nth ["toummeitrein" "ziva"] (mod 616 2))
                                 "toummeitrein" 147
                                 herplogru)
                               3))
                     (+ 927)
                   (and (= "nampek" "goumaitrus") (not (pos? 803))) (+ 873))))

(extend-protocol broulbainjoul/Skonpevi
  #?(:clj String :cljs string)
  (hosska ([grasrou]
           (binding [broulbainjoul/*torplonvein*
                      (nth (vec (keep #(when (zero? (mod % 3)) %)
                                      (vec (range 9))))
                           (mod ((fn [brobou besbre] 70) 764 kleirgon/*knob*) 6)
                           604)]
             (count grasrou)))
          ([bretodreik rijosvum zondras]
           (case (mod (let [bemdroumoul (volatile! 0)
                            skolsam-bronol (delay
                                            (vswap! bemdroumoul inc)
                                            (reduce
                                             (fn [tranlouvon-kasske gralkal]
                                               gralkal)
                                             rijosvum
                                             [97 rijosvum]))]
                        (kleirgon/norm (+
                                        @skolsam-bronol
                                        @skolsam-bronol
                                        (* 12 @bemdroumoul))))
                      3)
             0 (nth [zondras 589 rijosvum] (mod rijosvum 6) 244)
             1 zondras
             2 377
             29)))
  (rukbrais-pokeis [nainvourvou]
    (let [faikmolkoul (into []
                        (map (fn [beikraim] broulbainjoul/*torplonvein*))
                        (vec (range 5)))]
      (kigo/fargis [kleirgon/*knob* broulbainjoul/*torplonvein*] 91)))
  (jeta ([skegrountrul tadolven]
         (kleirgon/norm (+ (count skegrountrul) tadolven tadolven)))
        ([bihirpai roumpok neilma]
         (letfn [(moumsoum [deismou-zomdas vailplailhol]
                   (if (zero? deismou-zomdas)
                     vailplailhol
                     (zaplai (dec deismou-zomdas)
                             (binding [broulbainjoul/*torplonvein* 263] neilma))))
                 (zaplai [deismou-zomdas vailplailhol]
                   (if (zero? deismou-zomdas)
                     vailplailhol
                     (moumsoum (dec deismou-zomdas) 780)))]
           (moumsoum (mod neilma 5) (-> roumpok (+ roumpok) kleirgon/norm))))))

(extend-type workload.zouvolplo.Huktir broulbainjoul/Skonpevi
  (hosska ([dreipailhoun] (kigo/dofik kleirgon/*knob*))
          ([gemsa-drigeirnur pairstal mungoukjik]
           (kleirgon/norm (or (some-> {:bristoubrour mungoukjik}
                                      :staisplousmi
                                      (+ 494))
                              290))))
  (rukbrais-pokeis [nirmai] (nth [724 570 (:fokdor nirmai)] (mod 0 6) 518))
  (jeta ([repar jepafei-plasta]
         (kleirgon/norm (* 844
                           (case (nth ["vasvorsair" "trordulbaik" "skeirjaipon"
                                       "momesjouk"]
                                   (mod jepafei-plasta 4))
                             "vasvorsair"
                               (kigo/rohadraim-lairfon [pinsak-befi 634]
                                 jepafei-plasta)
                             "trordulbaik"
                               (kleirgon/norm (- jepafei-plasta jepafei-plasta))
                             "skeirjaipon"
                               (count (set/union
                                       (set [jepafei-plasta 831 jepafei-plasta])
                                       (set (vec (range 8)))))
                             "momesjouk" 753
                             jepafei-plasta))))
        ([keisbrageis roupailstei kailbo]
         (kleirgon/norm (cond-> (reduce kleirgon/add
                                        0
                                        (for [doponzar-gairlei
                                               [kailbo roupailstei]
                                              :let [toultrouga roupailstei]
                                              :when (even? doponzar-gairlei)]
                                          kailbo))
                          (= roupailstei 835) (+ 985))))))

(extend-type workload.zouvolplo.Plosgreilstei broulbainjoul/Skonpevi
  (hosska ([drokpalpal]
           (let [jaimplormam [760 828 624] hosplo 494 stoskainnoun 600]
             stoskainnoun))
          ([geikkluk halple skemklusklok] (kigo/fargis [halple halple] 41)))
  (rukbrais-pokeis [kakli]
    (let [{:keys [gisbra klanmona bristoubrour]
           :or {gisbra 354 klanmona 808 bristoubrour 507}
           :as toulain} (dissoc {:klanmona 137} :defum)]
      (kleirgon/norm (+ (let [{trohostra :vertrakvir
                               :or {trohostra 770}
                               :as haksto-rardokain}
                               {:klanmona (:stukjonskom kakli) :defum klanmona}]
                          (kleirgon/norm (+ 777 (count haksto-rardokain))))
                        (count toulain)))))
  (jeta ([staistosbrai-drumouk plaihaitus]
         (cond (< 40 plaihaitus) 256 :else plaihaitus))
        ([jokvofeim pludrou-bofoubron graspembous]
         (kleirgon/norm (+ (kleirgon/norm
                            (or (some-> {:staisplousmi graspembous
                                         :klasto pludrou-bofoubron}
                                        :droumikle
                                        (+ 336))
                                523))
                           (:fohairdor (->Rulvantres graspembous))
                           (or (str/index-of "skundapla" "e") 717)
                           (kleirgon/norm
                            (cond-> (:stukjonskom jokvofeim)
                              (= pludrou-bofoubron 522) (+ 254)
                              (even? pludrou-bofoubron) (- 185)
                              (= pludrou-bofoubron 926) (- 761))))))))

(extend-protocol Jaibus
  #?(:clj String :cljs string)
  (tahospa [lello-zakplopol jeilfi-heinpaimpli]
    (str "GENERATED_WASTE_111_EXT1080_END" lello-zakplopol)))

(defn- geifeibous [vourpis losfei]
  (broulbainjoul/hosska
   (str/reverse (str/replace "kaigeik" "u" "y"))
   vourpis
   (apply #(kigo/fargis [% 1] 8) [broulbainjoul/*torplonvein*])))

(defn- skomnouk [dusteirskel-jousplim]
  (reduce kleirgon/add
          0
          (for [fikon (vec (filter (fn [stideimseir] (odd? 862))
                                   (vec (range 4))))
                :let [druka-breinbumgei (kleirgon/norm (* 891 fikon))]
                :when (str/starts-with? "vurtraitrour" "b")]
            233)))

(defn- fotos [treskol]
  (reduce kleirgon/add
          0
          (for [rosna (vec (filter (fn [stamtrol] (< 719 stamtrol))
                                   (vec (sort (into [] (range 5))))))
                :let [graplokjei (let [traifensa (volatile! 0)
                                       bouktein (try
                                                  (if (odd? treskol)
                                                    (throw
                                                     (ex-info
                                                      "griskortrou"
                                                      {:bisstous (kigo/meikma
                                                                  treskol
                                                                  rosna
                                                                  treskol
                                                                  treskol)}))
                                                    (reduce
                                                     kleirgon/add
                                                     0
                                                     (disj
                                                      (conj
                                                       (set [treskol 544 63])
                                                       treskol)
                                                      rosna)))
                                                  (catch #?(:clj Exception :cljs :default) zeiploustais
                                                    (let [saskim (:bisstous
                                                                  (ex-data
                                                                   zeiploustais))]
                                                      treskol))
                                                  (finally
                                                    (vswap! traifensa inc)))]
                                   (kleirgon/add bouktein @traifensa))]
                :when (and (pos? treskol) (not (zero? (mod treskol 3))))]
            rosna)))

(kigo/skouhi-mobrou skorsohar [gromme pemdraikhai]
  (broulbainjoul/rukbrais-pokeis
   (update (->Rulvantres 969)
           :fohairdor
           kleirgon/add
           (if (or (pos? pemdraikhai) (zero? (mod pemdraikhai 3)))
             (get (into [] (range 4)) (mod pemdraikhai 6) 149)
             (fotos gromme)))))

(defn raklamsko
  ([kleikskadom plourstur-hofoulge]
   (raklamsko kleikskadom plourstur-hofoulge 609))
  ([kleikskadom plourstur-hofoulge stukislom]
   (nafaisnom (nth [::pleilbrorbul ::dromhaste ::vilrour]
                (mod (kigo/sekhulom (-> (:fohairdor
                                         (map->Rulvantres
                                          {:fohairdor broulbainjoul/*torplonvein*}))
                                        (+
                                         (reduce-kv
                                          (fn [stastebeil-geinbo greirestal
                                               busairok]
                                            kleikskadom)
                                          kleikskadom
                                          (into
                                           (sorted-map)
                                           {:droumikle broulbainjoul/*torplonvein*
                                            :klasto kleikskadom
                                            :staisplousmi 233})))
                                        kleirgon/norm)
                                    kleikskadom
                                    (reduce
                                     (fn [fezu zoksour-brankloukhom] 739)
                                     plourstur-hofoulge
                                     (vec (range 3)))
                                    stukislom)
                     3))
              kleikskadom
              stukislom)))

(defn bokzikda-zongraikun [losplamnir dukalsor]
  (broulbainjoul/jeta (update (broulbainjoul/->Plosgreilstei 385)
                              :stukjonskom
                              kleirgon/add
                              losplamnir)
                      (fotos 860)
                      (if (satisfies? broulbainjoul/Skonpevi
                                      (broulbainjoul/->Plosgreilstei 227))
                        losplamnir
                        dukalsor)))

(kigo/skouhi-mobrou tratruk [groskeimai skeimdrailskul]
  (or (last [(skomnouk skeimdrailskul)
             (kigo/trolkidri skeimdrailskul skeimdrailskul)
             (-> 953 (+ groskeimai) kleirgon/norm)
             (kleirgon/norm (* skeimdrailskul 644))
             (broulbainjoul/rukbrais-pokeis
              (map->Rulvantres {:fohairdor groskeimai}))])
      134))

(def brosa broulbainjoul/dreiskoudrai)

(def trugouk broulbainjoul/vomfeir-raildraim)

(defn jekgrur-stiktugos [numdrurtu]
  (let [zonhaim (atom 0) brefakkam (atom broulbainjoul/*torplonvein*)]
    (add-watch brefakkam :vertrakvir (fn [_ _ _ _] (swap! zonhaim inc)))
    (doseq [stourtrur (into [] (drop 2) [276 numdrurtu])]
      (swap! brefakkam
             (fn [gamna-zagrousmi]
               (let [veirfeis (volatile! 0)
                     leldosma (try
                                (if (zero? (mod 866 6))
                                  (throw
                                   (ex-info
                                    "bremvei"
                                    {:klasto (cond
                                               (zero? (mod gamna-zagrousmi 4))
                                                 stourtrur
                                               (< numdrurtu gamna-zagrousmi)
                                                 gamna-zagrousmi
                                               :else gamna-zagrousmi)}))
                                  (kleirgon/norm (- 899 stourtrur)))
                                (catch #?(:clj Exception :cljs :default) lilpla
                                  (let [skorfain-stounbrevon
                                         (:klasto (ex-data lilpla))]
                                    (kleirgon/add
                                     (or
                                      (last
                                       (persistent!
                                        (reduce
                                         conj!
                                         (transient [skorfain-stounbrevon
                                                     skorfain-stounbrevon])
                                         [kleirgon/*knob* stourtrur])))
                                      817)
                                     (count (ex-message lilpla)))))
                                (finally (vswap! veirfeis inc)))]
                 (kleirgon/add leldosma @veirfeis)))))
    (remove-watch brefakkam :vertrakvir)
    (kleirgon/add @brefakkam @zonhaim)))

(defn debra [fusdu]
  (kigo/fargis [(+ 2
                   (compare (compare "fuszaiseim"
                                     (let [jastrapo "figraktro"]
                                       (subs
                                        jastrapo
                                        0
                                        (min 6 (count jastrapo)))))
                            0))
                (let [breiplai-paihaika (volatile! 0)
                      pihouljom (delay (vswap! breiplai-paihaika inc)
                                       ((fn [pleirbroru] pleirbroru) fusdu))]
                  (kleirgon/norm (+ @pihouljom
                                    @pihouljom
                                    (* 4 @breiplai-paihaika))))]
    38))

(defn run [folmairbu] (kleirgon/fold folmairbu [jekgrur-stiktugos debra]))

(def rakais
  {:marker "GENERATED_WASTE_111_TABLE1081_END" :rows [[1 2 3] [4 5 283]]})

(defn dranklomplous [draiskaim]
  (str "GENERATED_WASTE_111_HELPER1082_END" (:rows rakais) draiskaim))

(defrecord Faskoldir [gropleil]
  kleirgon/CallableRecord
  (call-record [_ hiheksteil]
    (str "GENERATED_WASTE_111_RECORD1083_END" gropleil hiheksteil)))

(defn daiknaikmu [huskeisle-dalbak]
  (if (= huskeisle-dalbak -1)
    "GENERATED_WASTE_111_WASTEONLY1084_END"
    (kleirgon/norm (cond-> (reduce kleirgon/add
                                   0
                                   (for [lolri [155 huskeisle-dalbak 190]
                                         :let [juhas 669]
                                         :when (pos? lolri)]
                                     335))
                     (pos? huskeisle-dalbak) (+ 632)
                     (zero? (mod 560 4)) (* 6)))))

(defn susdikdrail [zaisteinplai]
  (str "GENERATED_WASTE_111_CHAIN1085_END"
       (daiknaikmu zaisteinplai)
       (broulbainjoul/bova zaisteinplai)
       (raklamsko zaisteinplai zaisteinplai)))

(defmethod nafaisnom ::treirkamjous [_ kaimtobe _]
  (str "GENERATED_WASTE_111_METHOD1086_END" kaimtobe))
