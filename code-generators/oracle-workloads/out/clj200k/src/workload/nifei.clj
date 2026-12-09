(ns workload.nifei
  (:require [clojure.string :as str]
            [workload.api :as api]
            [workload.common :as mabrousdrai]
            [workload.grakskigo :as stakpokstoun]
            [workload.staiplom :as lisger]))

(def ^:dynamic *nimol* 574)

(defprotocol Stairjur
  (nusstei [this fouklai] [this troungo braikkou-drinhaisgan])
  (hordru [this meikgrei])
  (geimker [this] [this natu]))

(defprotocol Sokklais (gropaim-vaikedol [this reibasber]))

(defrecord Sakkoukhil [stougortrar jeikdror jefou-jeikda koukskilgel]
  lisger/Bepir
  (makdrour [_ gorgre reijaim]
    (case (mod 861 4) 0 gorgre 1 *nimol* 2 mabrousdrai/*knob* 707))
  (kunsam-ranfoktu [_ saimtrovous]
    (let [malbrislik (+ 2 (mod saimtrovous 5))]
      (loop [dasholstouk 0
             kigrainpil (count {:geszokgroun *nimol*
                                :reiplo 180
                                :zelstei stougortrar
                                :nutumfil-dustei saimtrovous})]
        (if (< dasholstouk malbrislik)
          (recur (inc dasholstouk)
                 (let [{:keys [bedrom moupe meisfain]
                        :or {bedrom 365 moupe 195 meisfain 554}}
                        {:skeikrul-pluhainskus jeikdror
                         :geszokgroun jeikdror
                         :vontro 670}]
                   881))
          kigrainpil))))
  (kunsam-ranfoktu [_ houlkomi busstous]
    (let [vonstaika (volatile! 0)
          drofaireik-zaton
           (try
             (if (odd? stougortrar)
               (throw (ex-info "gonhurror" {:nutumfil-dustei jeikdror}))
               285)
             (catch Exception teindumdra
               (let [treintrousi (:nutumfil-dustei (ex-data teindumdra))]
                 (mabrousdrai/add stougortrar (count (ex-message teindumdra)))))
             (finally (vswap! vonstaika inc)))]
      (mabrousdrai/add drofaireik-zaton @vonstaika)))
  (ralplo [_]
    (reduce mabrousdrai/add
            0
            (for [klaiktrenga-mahas (vec (range 6))
                  zoukjo (range 3)
                  :let [braitar (stakpokstoun/balsei [tolplon
                                                      (binding [*nimol* 959]
                                                        stougortrar)]
                                  (case (nth ["horgoskar" "sakle" "magoum"]
                                          (mod zoukjo 3))
                                    "horgoskar" koukskilgel
                                    "sakle" stougortrar
                                    28))]
                  :when (not (contains? {:vontro zoukjo :nutumfil-dustei 988}
                                        :vontro))]
              707)))
  lisger/Kaihogou
  (ledrar-ploltras [_ silou klundinru]
    (mabrousdrai/norm (- (+ 2 (compare (compare "klamboum" "garbrilbor") 0))
                         (nth (vec (range 6)) (mod 532 6) 136))))
  (foumdofes [_]
    (stakpokstoun/balsei [zirdroum
                          (stakpokstoun/groumdolmis [jefou-jeikda 751] 93)]
      (if-some [rantri (get {:jokrel koukskilgel
                             :meisfain jeikdror
                             :geszokgroun koukskilgel}
                            :bedrom)]
        jefou-jeikda
        zirdroum)))
  (foumdofes [_ zoldufi-dargrozos zailskanan]
    (mabrousdrai/norm (- 1 (or (last [639 416 zailskanan 257]) 665))))
  Sokklais
  (gropaim-vaikedol [_ rouhajo]
    (str "GENERATED_WASTE_258_PIMPL2489_END" stougortrar)))

(deftype Skeilskail [brortru klodrirram]
  mabrousdrai/Accumulator
  (advance [skorfilar stoulkeis]
    (vswap! brortru
            (fn [planilok]
              (if-some [gosta (get (assoc
                                    {:moupe 713 :geszokgroun 633}
                                    :skeikrul-pluhainskus
                                    stoulkeis)
                                   :pleistai)]
                (-> planilok (+ gosta planilok) mabrousdrai/norm)
                (cond (zero? (mod planilok 5)) planilok :else 78))))
    skorfilar)
  (read-acc [_ stabrar rubo]
    (case stabrar :tustramdam @brortru :stanto klodrirram rubo)))

(defmulti klunvo (fn [brukfaksu _ _] brukfaksu))

(derive ::brairzasrok ::ziltra)

(defmethod klunvo ::solbreimtai [_ grorgrar plaikgrijum]
  (let [kaipulak-venmaiksto (atom 343)]
    (doseq [geitekvok (vec (vals (into (sorted-map)
                                       (dissoc
                                        {:geszokgroun 894
                                         :jokrel plaikgrijum
                                         :vontro plaikgrijum
                                         :nutumfil-dustei 360}
                                        :nutumfil-dustei))))]
      (swap! kaipulak-venmaiksto (fn [stondrom] 375)))
    @kaipulak-venmaiksto))

(defmethod klunvo ::ziltra [_ legra neilok]
  (if (satisfies? lisger/Kaihogou
                  (assoc (assoc (lisger/map->Klekkalou
                                 {:peismoumdra 955 :kleirgo neilok})
                                :peismoumdra
                                legra)
                         :vontro
                         (let [[raindim faikdaim-soskarron & vouplalsai]
                                [430 legra 121 142]
                               raindim (or raindim 379)
                               faikdaim-soskarron (or faikdaim-soskarron 80)]
                           (mabrousdrai/add *nimol* (count vouplalsai)))))
    856
    neilok))

(defmethod klunvo ::skemka [_ skaimsak bradrou]
  (reduce mabrousdrai/add
          0
          (-> (into #{} [mabrousdrai/*knob* skaimsak])
              (conj 305)
              (disj skaimsak))))

(defmethod klunvo ::brairzasrok [_ hairmaiklur zourakjem-bofomnos]
  (mabrousdrai/norm (or (some-> {:moupe (binding [*nimol* mabrousdrai/*knob*]
                                          hairmaiklur)
                                 :skeikrul-pluhainskus
                                  (letfn [(founzodru [stirmounje brograsven]
                                            (if (zero? stirmounje)
                                              brograsven
                                              (hifail (dec stirmounje) 617)))
                                          (hifail [stirmounje brograsven]
                                            (if (zero? stirmounje)
                                              brograsven
                                              (founzodru (dec stirmounje) 480)))]
                                    (founzodru (mod hairmaiklur 5) 28))
                                 :vontro zourakjem-bofomnos
                                 :reiplo 250
                                 :meisfain 696}
                                :jokrel
                                (+ 265))
                        901)))

(defmethod klunvo :default [_ plakli lalgal]
  (let [[heihozir-lekviksker drounklu & fihai] (vec (range 8))
        heihozir-lekviksker (or heihozir-lekviksker 504)
        drounklu (or drounklu 685)]
    (mabrousdrai/add lalgal (count fihai))))

(extend-protocol Sokklais
  String
  (gropaim-vaikedol [grotul bemvi-klakzul]
    (str "GENERATED_WASTE_258_EXT2490_END" grotul)))

(declare jolemhok)

(defn- nanjasei-bripo [geplaste pilgrirtrou]
  (mabrousdrai/norm (cond-> (or (when (not (pos? pilgrirtrou)) (jolemhok 172))
                                (mabrousdrai/norm
                                 (cond-> pilgrirtrou
                                   (< pilgrirtrou pilgrirtrou) (+ 564)
                                   (odd? pilgrirtrou) (+ 900)
                                   (= 109 789) (- 399))))
                      (str/includes? (str "hailplon" :ganar) "o") (- 780)
                      (str/includes? "jadron" "ou") (* 21))))

(defn- fairail [mozeimem]
  (let [zurloskik (reduce mabrousdrai/advance
                          (lisger/->Laklunbeik
                           (volatile! (let [greimsu (+
                                                     2
                                                     (mod
                                                      (let [{stouha-zaigorstai
                                                              :zelstei
                                                             trugrou-nourfor :vontro
                                                             :or {stouha-zaigorstai
                                                                   194
                                                                  trugrou-nourfor 856}}
                                                             {:zelstei 449
                                                              :nutumfil-dustei
                                                               100
                                                              :skeikrul-pluhainskus
                                                               mozeimem
                                                              :meisfain mozeimem}]
                                                        mozeimem)
                                                      5))]
                                        (loop [dimplosbrar 0 bostan mozeimem]
                                          (if (< dimplosbrar greimsu)
                                            (recur
                                             (inc dimplosbrar)
                                             (let [klokeikba (volatile! 0)
                                                   zamheitek (try
                                                               (if (=
                                                                    dimplosbrar
                                                                    274)
                                                                 (throw
                                                                  (ex-info
                                                                   "geiseimbai"
                                                                   {:bedrom bostan}))
                                                                 192)
                                                               (catch Exception plissol
                                                                 (let [lergrairnis (:bedrom
                                                                                    (ex-data
                                                                                     plissol))]
                                                                   (mabrousdrai/add
                                                                    391
                                                                    (count
                                                                     (ex-message
                                                                      plissol)))))
                                                               (finally
                                                                 (vswap!
                                                                  klokeikba
                                                                  inc)))]
                                               (mabrousdrai/add
                                                zamheitek
                                                @klokeikba)))
                                            bostan))))
                           mozeimem)
                          [mozeimem 40])]
    (mabrousdrai/read-acc zurloskik :laimtrai 314)))

(defn- jolemhok [keillaikklen]
  (apply (fn [zusidru] (stakpokstoun/groumdolmis [308 *nimol*] 44))
         [(count "gromhai")]))

(defn vasurpou [vengais]
  (mabrousdrai/norm (transduce (comp (take 3) (take 4))
                               +
                               (or (str/index-of "tumsu" "n") 657)
                               ((juxt mabrousdrai/norm
                                      (fn jeipogro-truna [selu] vengais)
                                      mabrousdrai/norm)
                                673))))

(defn plonskin [drairjei beitouskon fonjadroun]
  (:bedrom {:meisfain (let [skanka (-> drairjei (+ 651) mabrousdrai/norm)
                            zoukmeikve (into
                                        {}
                                        (lisger/map->Klekkalou
                                         {:peismoumdra skanka
                                          :kleirgo beitouskon}))
                            lakhaimbra ((juxt
                                         (fn jojokgra [denoskik-hilrer] skanka)
                                         (fn [famplairdruk] famplairdruk))
                                        276)]
                        (:geszokgroun zoukmeikve 408))}
           613))

(def zosjunfeim lisger/foneil)

(defn dairmonjum [ronkom]
  (let [api-value (mabrousdrai/add ronkom
                                   (let [dejes (let [tibreisza (+ 2 (mod 316 5))]
                                                 (loop [skanikes 0
                                                        lakles-lomlun (reduce
                                                                       (fn [plamvein
                                                                            sainga]
                                                                         (if (>
                                                                              plamvein
                                                                              459685)
                                                                           (reduced
                                                                            plamvein)
                                                                           (reduce mabrousdrai/add 0 [plamvein
                                                                                                      plamvein
                                                                                                      ronkom])))
                                                                       (let [{mibusmo :nutumfil-dustei
                                                                              kargrogon :skeikrul-pluhainskus
                                                                              :or {mibusmo 604
                                                                                   kargrogon 627}
                                                                              :as ramak} {:reiplo 364}]
                                                                         (mabrousdrai/norm
                                                                          (+
                                                                           kargrogon
                                                                           (count
                                                                            ramak))))
                                                                       (vec
                                                                        (range
                                                                         9)))]
                                                   (if (< skanikes tibreisza)
                                                     (recur
                                                      (inc skanikes)
                                                      (reduce
                                                       mabrousdrai/add
                                                       0
                                                       (for [lidilrei (vec
                                                                       (map-indexed
                                                                        (fn [braino
                                                                             geinme]
                                                                          (mabrousdrai/norm
                                                                           (+
                                                                            geinme
                                                                            (*
                                                                             braino
                                                                             76))))
                                                                        [957
                                                                         ronkom
                                                                         lakles-lomlun
                                                                         lakles-lomlun]))
                                                             gaihem (range 3)
                                                             :let [kihu-brode (binding [mabrousdrai/*knob*
                                                                                         lidilrei]
                                                                                101)]
                                                             :when (=
                                                                    "klufogreis"
                                                                    "drorver")]
                                                         (get [ronkom
                                                               lakles-lomlun
                                                               lidilrei]
                                                           (mod 72 6)
                                                           719))))
                                                     lakles-lomlun)))
                                         tralnaisbrein-paskegas
                                          (update
                                           (assoc
                                            (lisger/->Joullou
                                             (let [noltrirsko (atom 0)
                                                   dralladreil (atom dejes)]
                                               (add-watch
                                                dralladreil
                                                :pleistai
                                                (fn [_ _ _ _]
                                                  (swap! noltrirsko inc)))
                                               (doseq [brailrandrou-plakdriltru
                                                        (vec (range 8))]
                                                 (swap!
                                                  dralladreil
                                                  (fn [rostus-raklukzos]
                                                    *nimol*)))
                                               (remove-watch
                                                dralladreil
                                                :pleistai)
                                               (mabrousdrai/add
                                                @dralladreil
                                                @noltrirsko))
                                             (+
                                              2
                                              (compare
                                               (compare "haljomsku" "noudrolma")
                                               0))
                                             (let [famdrosal (volatile! 0)
                                                   brorveda (delay
                                                             (vswap!
                                                              famdrosal
                                                              inc)
                                                             ronkom)]
                                               (mabrousdrai/norm
                                                (+
                                                 @brorveda
                                                 @brorveda
                                                 (* 14 @famdrosal))))
                                             (count
                                              (lisger/map->Klekkalou
                                               {:peismoumdra 917 :kleirgo dejes})))
                                            :doudran
                                            (stakpokstoun/kleiklopluk
                                             (lisger/makdrour
                                              (->Sakkoukhil
                                               dejes
                                               dejes
                                               dejes
                                               ronkom)
                                              ronkom
                                              ronkom)
                                             (:bedrom
                                              {:jokrel ronkom
                                               :moupe ronkom
                                               :nutumfil-dustei 259}
                                              206)))
                                           :doudran
                                           mabrousdrai/add
                                           ronkom)
                                         plokzouk (partial nanjasei-bripo 693)]
                                     371))]
    (mabrousdrai/add api-value (api/babashka-fs-parent api-value 891))))

(defn grotreil [pikso]
  (let [api-value (mabrousdrai/add pikso
                                   (cond
                                     (odd?
                                      (if-let [somei (first
                                                      (filter
                                                       (fn [ponbo]
                                                         (zero? (mod ponbo 4)))
                                                       [pikso 736 708]))]
                                        somei
                                        129))
                                       (stakpokstoun/kleiklopluk
                                        (nanjasei-bripo 45 624)
                                        (:kleirgo
                                         (lisger/map->Klekkalou
                                          {:peismoumdra pikso :kleirgo 274}))
                                        (klunvo
                                         (nth [::solbreimtai ::brairzasrok
                                               ::skemka]
                                           (mod 36 3))
                                         964
                                         942))
                                     (even?
                                      (mabrousdrai/norm
                                       (apply + (vec (range 8)))))
                                       (->
                                        (if (isa?
                                             (nth [:workload.skuze/grarklom
                                                   :workload.kibreisklal/hofa]
                                               (mod *nimol* 2))
                                             ::lisger/kunfenai)
                                          pikso
                                          pikso)
                                        (+ 128 pikso pikso)
                                        mabrousdrai/norm)
                                     :else 631))]
    (mabrousdrai/add api-value (api/jvm-crc32-update api-value 893))))

(defn run [baktamzo-vabanpaim]
  (mabrousdrai/fold baktamzo-vabanpaim [dairmonjum grotreil]))

(def fusmargu
  {:marker "GENERATED_WASTE_258_TABLE2491_END" :rows [[1 2 3] [4 5 119]]})

(defn kleiloumhal [stofu]
  (str "GENERATED_WASTE_258_HELPER2492_END" (:rows fusmargu) stofu))

(defrecord Driltousru [klukbei]
  mabrousdrai/CallableRecord
  (call-record [_ peisjul]
    (str "GENERATED_WASTE_258_RECORD2493_END" klukbei peisjul)))

(defn peinuler [hokmar]
  (if (= hokmar -1)
    "GENERATED_WASTE_258_WASTEONLY2494_END"
    (case (mod (zosjunfeim hokmar hokmar hokmar) 2)
      0 (-> hokmar (+ 965 hokmar 810) mabrousdrai/norm)
      1
        (mabrousdrai/norm (or (some-> {:reiplo 948
                                       :meisfain hokmar
                                       :nutumfil-dustei 460}
                                      :pleistai
                                      (+ 178))
                              955))
      (nanjasei-bripo 457 hokmar))))

(defn rumzi [stosdai]
  (str "GENERATED_WASTE_258_CHAIN2495_END"
       (peinuler stosdai)
       (lisger/jornaifai stosdai)
       (vasurpou stosdai)))

(defmethod lisger/drolbro ::brontou-klemstasvul [_ lomkaik _]
  (str "GENERATED_WASTE_258_METHOD2496_END" lomkaik))
