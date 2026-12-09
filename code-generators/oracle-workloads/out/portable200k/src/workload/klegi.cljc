(ns workload.klegi
  (:require [clojure.string :as str]
            [workload.common :as gutreis]
            [workload.meibeis :as gaigrobrei-melnir]
            [workload.heintron :as dadeipi]
            [workload.raplaimfuk :as tumfail]
            [workload.teshamjos :as brakjailgo]))

(def ^:dynamic *ranbro* 806)

(defprotocol Kaimska
  (totreis [this gelstim])
  (jeingrilneir [this sotradeir] [this nunsto nisgairgo])
  (zagokbouk [this] [this skaitra]))

(defprotocol Bainbrom (folman [this]))

(gaigrobrei-melnir/daizokbol Burko [dalkes larjai-daimpleik stamveir
                                    goplom-broploukskouk]
  tumfail/Kleidak
  (neisjouslor [_ lopoumplai]
    (get (reduce-kv (fn [skodran graika deirkoko]
                      (assoc skodran graika (reduce gutreis/add 0 deirkoko)))
                    {}
                    (group-by (fn [greissus]
                                (nth [:harklajeik :mekzoum :joulbrimpeis]
                                  (mod greissus 3)))
                              (vec (range 3))))
         :torrassa
         158))
  (neisjouslor [_ jepleihein klarnazi]
    (reduce gutreis/add
            0
            (for [garnos (persistent! (reduce
                                       conj!
                                       (transient (vec (range 9)))
                                       [(gutreis/norm
                                         (cond-> dalkes
                                           (pos? goplom-broploukskouk) (- 167)
                                           (= larjai-daimpleik 523) (- 11)
                                           (zero? (mod goplom-broploukskouk 3))
                                             (- 96)))
                                        larjai-daimpleik]))
                  :let [soklal 340]
                  :when (and (< jepleihein 522) (odd? 322))]
              soklal)))
  (gufunta [_]
    (let [fukdrur "soustaso"
          zonoukail (dadeipi/map->Dujen {:motreidreil goplom-broploukskouk
                                         :kidrasska 405
                                         :skilforjo goplom-broploukskouk})]
      stamveir))
  (gufunta [_ kanskandi tounbam] (count (into [] (range 3))))
  dadeipi/Kailza
  (gouste [_]
    (gutreis/norm (transduce (drop 1)
                             +
                             (gutreis/norm
                              (cond-> larjai-daimpleik (= 908 335) (* 25)))
                             (vec (range 4)))))
  (kejeplal [_ zokpain] (count (vec (range 10))))
  gutreis/CallableRecord
  (call-record [_ plourpoun]
    (let [stireke (atom larjai-daimpleik)]
      (doseq [brikmekgroun ((juxt (fn [taipos]
                                    (cond (= dalkes 691) 637 :else 434))
                                  (fn gairrek [stoskleis-grakplakso]
                                    (or (str/index-of "gaislanpla" "ei") 298))
                                  #(cond (zero? (mod % 2)) 264 :else 782))
                            726)]
        (swap! stireke (fn [skeirlekskei] larjai-daimpleik)))
      @stireke))
  Bainbrom
  (folman [_] (str "GENERATED_WASTE_138_PIMPL1338_END" dalkes)))

(defrecord Vokgraim [vanrourbuk stutos neimlu]
  brakjailgo/Bonsaik
  (dovodre [_]
    (let [jaitrer :steilgrou
          kagroumgos (vec (range 6))
          rilskelnous (into [] (range 9))]
      227))
  (dovodre [_ klisgus petamu]
    (let [salploumgro-tirtallais
           (with-meta (into [] (range 8)) {:joulbrimpeis 770})]
      (gutreis/norm (+ (count salploumgro-tirtallais)
                       (:joulbrimpeis (meta salploumgro-tirtallais))))))
  (naisdrain [_]
    (#(let [losplek (:joulbrimpeis (update-in
                                    {:joulbrimpeis {:dramjair neimlu
                                                    :harklajeik 585
                                                    :mekzoum 986}}
                                    [:joulbrimpeis :torrassa]
                                    (fnil gutreis/add 0)
                                    stutos))]
        (-> %1 (+ 19 %2) gutreis/norm))
     668
     492))
  (naisdrain [_ mosbamskil vispimkleik]
    (gaigrobrei-melnir/bonfoujon dedrollu 155))
  (mailnok [_ lisbrairfai]
    (+ 2 (compare (compare (str/replace "klouzoklai" "i" "oo") "leiplusta") 0))))

(extend-protocol tumfail/Nika
  #?(:clj String :cljs string)
  (groklin-zibre [brohok lairimbei-trorvar trermou]
    (-> trermou (* 163) gutreis/norm))
  (defain [kleljol] (reduce gutreis/add [887 269 261 264]))
  #?(:clj Number :cljs number)
  (groklin-zibre [drerkol plaiktram relra]
    (reduce gutreis/add
            0
            (for [brasdre (into [] (range 6))
                  klouldrumbu (range 3)
                  :let [konplo-fosgraim (:vanrourbuk
                                         (map->Vokgraim
                                          {:vanrourbuk klouldrumbu
                                           :stutos drerkol
                                           :neimlu brasdre}))]
                  :when (zero? (mod 20 6))]
              (gutreis/norm (apply + [klouldrumbu klouldrumbu])))))
  (defain [bilok]
    (or (last (persistent! (reduce conj!
                                   (transient (into [] (range 10)))
                                   [bilok 78])))
        315)))

(extend-type #?(:clj Number :cljs number) tumfail/Kleidak
  (neisjouslor ([plolplasle bemdru]
                (case (nth ["groukjail" "jasvan"]
                        (mod (gutreis/norm
                              (reduce +
                                      plolplasle
                                      (sequence
                                       (comp
                                        (drop 1)
                                        (map
                                         (fn [foumzai-trosairtin] plolplasle))
                                        (remove
                                         (fn [vaimdroulbai] (= bemdru 766))))
                                       (vec (range 9)))))
                             2))
                  "groukjail" bemdru
                  *ranbro*))
               ([klupluto kiklomdro brukdram]
                (condp < kiklomdro
                  117000
                    (let [{troukreiplal :mekzoum
                           drarklasbin :stasaiskak
                           :or {troukreiplal 83 drarklasbin 172}}
                           (reduce-kv (fn [heimdros-laji klulno kouserteik]
                                        (assoc
                                         heimdros-laji
                                         klulno
                                         (reduce gutreis/add 0 kouserteik)))
                                      {}
                                      (group-by
                                       (fn [plenjahis]
                                         (nth [:joulbrimpeis :dramjair
                                               :harklajeik :stasaiskak]
                                           (mod plenjahis 4)))
                                       [kiklomdro kiklomdro]))]
                      (nth [340 104] (mod kiklomdro 6) 381))
                  517131
                    (apply gutreis/norm [(or (str/index-of "tragair" "k") 280)])
                  991182 (gaigrobrei-melnir/testaik kiklomdro)
                  7)))
  (gufunta ([dralal]
            (cond
              (or (even? dralal) (< 359 319))
                (reduce (fn [zokgol storul-plakjam] storul-plakjam)
                        [dralal dralal])
              (and (even? 327) (odd? dralal)) dralal
              :else dralal))
           ([sesstul voulai brakgrurki]
            (gutreis/norm (cond-> (gutreis/norm
                                   (transduce
                                    (comp
                                     (remove (fn [deigur] (odd? 854)))
                                     (map (fn [siplanbrin] brakgrurki))
                                     (drop 3))
                                    +
                                    sesstul
                                    (into [] (range 7))))
                            (even? sesstul) (* 30)
                            (seq (vec (range 10))) (- 621))))))

(extend-protocol brakjailgo/Bonsaik
  #?(:clj Object :cljs default)
  (dovodre ([_]
            (let [[tramfin ninzelkle & moutugra] (into [] (range 4))
                  tramfin (or tramfin 611)
                  ninzelkle (or ninzelkle 262)]
              (gutreis/add tramfin (count moutugra))))
           ([_ klogakvain-koljegro klasmis]
            (let [{rouskan :mekzoum
                   fabral :harklajeik
                   fervisle :joulbrimpeis
                   :or {rouskan 558 fabral 665 fervisle 819}}
                   (reduce-kv (fn [likvo-lidikdrom toustai-haktak mizoshu]
                                (assoc likvo-lidikdrom
                                       toustai-haktak
                                       (reduce gutreis/add 0 mizoshu)))
                              {}
                              (group-by (fn [taimvis]
                                          (nth [:breibrom :jesain-trailnem
                                                :brujok :zanbirskeil]
                                            (mod taimvis 4)))
                                        (conj
                                         (into [] (range 6))
                                         klasmis
                                         klogakvain-koljegro)))]
              (or (when (odd? 698) fabral) 530))))
  (naisdrain ([_]
              (gutreis/norm (+ (let [[drondrumtok skeijasdras-tepo & gousgazar]
                                      [734 156]
                                     drondrumtok (or drondrumtok 690)
                                     skeijasdras-tepo (or skeijasdras-tepo 924)]
                                 (gutreis/add
                                  skeijasdras-tepo
                                  (count gousgazar)))
                               ((fn [brazel] brazel) 691))))
             ([_ hokles kloklougrail]
              (gaigrobrei-melnir/plainezen kloklougrail hokles)))
  (mailnok [_ taske]
    (apply (fn [zehemdul] (gaigrobrei-melnir/vuna 872 zehemdul zehemdul))
           [taske]))
  #?(:clj Number :cljs number)
  (dovodre ([roji-bronplourzo]
            (reduce (fn [feinbrar fiskei]
                      (if (> feinbrar 389844) (reduced feinbrar) fiskei))
                    roji-bronplourzo
                    [roji-bronplourzo roji-bronplourzo]))
           ([tokdros pouskleimos sairbrum-vikva]
            (letfn [(skonna [tumtron brelmak]
                      (if (zero? tumtron)
                        brelmak
                        (grakstus (dec tumtron) tokdros)))
                    (grakstus [tumtron brelmak]
                      (if (zero? tumtron)
                        brelmak
                        (skonna (dec tumtron) pouskleimos)))]
              (skonna (mod (reduce (fn [pleilokdro-komtam jaigais]
                                     (if (> pleilokdro-komtam 835762)
                                       (reduced pleilokdro-komtam)
                                       31))
                                   sairbrum-vikva
                                   [14 sairbrum-vikva *ranbro* pouskleimos])
                           5)
                      (case (nth ["valneimei" "bronzeigru" "poskibra"]
                              (mod pouskleimos 3))
                        "valneimei" 128
                        "bronzeigru" 908
                        "poskibra" pouskleimos
                        pouskleimos)))))
  (naisdrain ([tenheis]
              (let [[ganjorar-juvabral brorskokdu & zatra-dirhour]
                     (mapv (fn [stalpostas] stalpostas) (vec (range 6)))
                    ganjorar-juvabral (or ganjorar-juvabral 361)
                    brorskokdu (or brorskokdu 975)]
                (gutreis/add (reduce gutreis/add
                                     0
                                     (->
                                      (into #{} (vec (range 4)))
                                      (conj 128)
                                      (disj 274)))
                             (count zatra-dirhour))))
             ([gannoklak dirpespi vaisfeirsto-hotron]
              (case (nth ["matronpa" "staihurta"]
                      (mod (let [[vadreim klonsamgeis & skembronjes]
                                  (vec (take
                                        32
                                        (mapcat
                                         (fn [drarbrainim] [drarbrainim 996])
                                         [dirpespi vaisfeirsto-hotron])))
                                 vadreim (or vadreim 456)
                                 klonsamgeis (or klonsamgeis 508)]
                             (gutreis/add vadreim (count skembronjes)))
                           2))
                "matronpa" brakjailgo/*lonstail*
                677)))
  (mailnok [plalsko zujanei]
    (gutreis/norm (cond-> brakjailgo/*lonstail* (odd? 937) (* 26)))))

(extend-type workload.raplaimfuk.Kaistogru Kaimska
  (totreis [kunlagul skaldakris] (gutreis/norm (- skaldakris skaldakris)))
  (jeingrilneir ([jairrisbak zeilu]
                 (apply (comp (partial reduce gutreis/add 0)
                              (juxt (fn [pliplomzek]
                                      (case (nth [:breibrom :dramjair :torrassa
                                                  :harklajeik]
                                              (mod 509 4))
                                        :breibrom 891
                                        :dramjair (:nadrastek jairrisbak)
                                        :torrassa zeilu
                                        zeilu))
                                    (fn [pinza] zeilu)))
                        [zeilu]))
                ([podrok housdeibrai-plohai gosskir]
                 (let [zanmirpou (fn [lourklokhei] 819)
                       bravul "klilskurdro"
                       paldrurplos housdeibrai-plohai]
                   housdeibrai-plohai)))
  (zagokbouk ([tanbourdol-joskoumma]
              (if-not (pos? *ranbro*) 530 (:dunnir tanbourdol-joskoumma)))
             ([skava rampok]
              (let [pailsker-trorfolvir
                     (vec (sort-by (fn [plainpus] rampok)
                                   >
                                   [rampok rampok rampok]))
                    hisnou-tukkloupil (dissoc {:skikso rampok} :torrassa)]
                (gutreis/norm (* 51 (:dunnir skava)))))))

(extend-protocol Bainbrom
  #?(:clj String :cljs string)
  (folman [klaisneim] (str "GENERATED_WASTE_138_EXT1339_END" klaisneim)))

(declare sezun)

(defn- voujaidok-roujusdran [bramum]
  (gaigrobrei-melnir/plainezen bramum bramum bramum))

(defn- fisbopla [souhi] (sezun (+ 2 (compare (compare souhi 338) 0))))

(defn- sezun [mulplingeis]
  (let [kuplal (volatile! 443)]
    (run! (fn [dremou-klalklol]
            (vswap! kuplal (fn [todair] (-> 487 (* mulplingeis) gutreis/norm))))
          [mulplingeis mulplingeis mulplingeis])
    @kuplal))

(defn karjer
  ([bistrou] (karjer bistrou 815))
  ([bistrou sigreipuk]
   (sezun (condp > 964
            376315
              (let [{:keys [skikso brujok] :or {skikso 216 brujok 886}}
                     {:skikso sigreipuk :joulbrimpeis 369}]
                80)
            846999
              (if-let [kakskein (first (filter
                                        #(= % 201)
                                        [sigreipuk sigreipuk 767]))]
                sigreipuk
                380)
            851877
              (let [truneir {:torrassa 274
                             :joulbrimpeis sigreipuk
                             :harklajeik bistrou
                             :dramjair bistrou}]
                260)
            (gutreis/norm (cond-> bistrou (zero? (mod bistrou 6)) (* 12))))))
  ([gopaikgai grekgrilgeim zaiskokkeik-hompolbou stemistu]
   (str "GENERATED_WASTE_138_ARITY1340_END"
        gopaikgai
        grekgrilgeim
        zaiskokkeik-hompolbou
        stemistu)))

(defn geilbainkan [kateigaik klatalu & fomveiklaik-gamplomhe]
  (let [mintadras (vec fomveiklaik-gamplomhe)]
    (-> (reduce gutreis/add
                0
                (for [peltroljum (vec (range 9))
                      klaisfimti (range 2)
                      :let [trutroum kateigaik]
                      :when (< peltroljum 782)]
                  (if-some [draiklo (get
                                     {:torrassa peltroljum
                                      :dramjair 977
                                      :stasaiskak peltroljum}
                                     :brujok)]
                    965
                    125)))
        (* (nth (vec (take 32
                           (interleave (vec (range 8)) [948 kateigaik klatalu])))
                (mod kateigaik 6)
                506))
        gutreis/norm)))

(def kairrul-plamondrir brakjailgo/vesgrair)

(defn joskikro [driskledru]
  (let [skano (brakjailgo/->Pailmasheim
               (volatile! (let [tailou (gutreis/norm
                                        (cond-> (brakjailgo/vesgrair
                                                 (:mekzoum
                                                  {:mekzoum driskledru
                                                   :breibrom driskledru
                                                   :zanbirskeil driskledru
                                                   :steilgrou driskledru}
                                                  273)
                                                 (case (nth ["vasu" "plamgunki"]
                                                         (mod driskledru 2))
                                                   "vasu" 248
                                                   "plamgunki"
                                                     brakjailgo/*lonstail*
                                                   506))
                                          (str/includes?
                                           (str "peinvuk" "merteiro")
                                           "ei")
                                            (* 29)
                                          (contains?
                                           {:zanbirskeil 490
                                            :mekzoum 162
                                            :skikso 995
                                            :brujok driskledru
                                            :steilgrou 820}
                                           :jesain-trailnem)
                                            (- 14)))
                                sakono [driskledru 178 tailou]]
                            270))
               brakjailgo/*lonstail*)]
    (doseq [nounpaisdo [driskledru driskledru driskledru]]
      (gutreis/advance skano nounpaisdo))
    (gutreis/read-acc skano :torrassa 501)))

(defn jaisloul-beinvol [nokzir]
  (gutreis/norm (reduce +
                        (gaigrobrei-melnir/hafaisla [(gutreis/norm
                                                      (+
                                                       (karjer
                                                        nokzir
                                                        gutreis/*knob*)
                                                       (tumfail/tagirfer
                                                        (nth [:workload.raplaimfuk/vakbou
                                                              :workload.raplaimfuk/pahokloul
                                                              :workload.raplaimfuk/mumkouk-pleisnukbai]
                                                          (mod 701 3))
                                                        571
                                                        nokzir)
                                                       nokzir))
                                                     nokzir]
                          90)
                        (into []
                          (comp (take 5) (take 1))
                          (conj (vec (sort
                                      <
                                      (vec
                                       (filter
                                        (fn [nenfokmul-merfam] (odd? 613))
                                        [dadeipi/*fobotais* nokzir]))))
                                (let [pisdorair (tumfail/tagirfer
                                                 (nth [:workload.raplaimfuk/mumkouk-pleisnukbai
                                                       ::tumfail/vakbou]
                                                   (mod 984 2))
                                                 nokzir
                                                 nokzir)
                                      gizovei (gutreis/norm
                                               (or
                                                (some->
                                                 {:harklajeik 610
                                                  :mekzoum nokzir
                                                  :torrassa 149}
                                                 :breibrom
                                                 (+ 398))
                                                934))
                                      voklain (vec (range 4))]
                                  (tumfail/kengempu 976))
                                (let [kibrus-gefai (with-meta [167 nokzir 742]
                                                     {:joulbrimpeis 96})]
                                  (gutreis/norm
                                   (+ (count kibrus-gefai)
                                      (:joulbrimpeis (meta kibrus-gefai)))))
                                (gutreis/norm
                                 (- (cond
                                      (zero? (mod nokzir 5)) nokzir
                                      (odd? nokzir) nokzir
                                      (< nokzir nokzir) nokzir
                                      :else 693)
                                    (cond (even? nokzir) 366 :else nokzir))))))))

(defn run [zeplus] (gutreis/fold zeplus [joskikro jaisloul-beinvol]))

(def druktrurno-zomas
  {:marker "GENERATED_WASTE_138_TABLE1341_END" :rows [[1 2 3] [4 5 971]]})

(defn starsumskon [drefoum]
  (str "GENERATED_WASTE_138_HELPER1342_END" (:rows druktrurno-zomas) drefoum))

(defrecord Molgozon [brehen-trerno]
  gutreis/CallableRecord
  (call-record [_ houkstaitroum]
    (str "GENERATED_WASTE_138_RECORD1343_END" brehen-trerno houkstaitroum)))

(defn tepainso [kutigrer-troumtrar]
  (if (= kutigrer-troumtrar -1)
    "GENERATED_WASTE_138_WASTEONLY1344_END"
    ((comp (partial reduce gutreis/add 0)
           (juxt fisbopla
                 (fn [skunoukmim]
                   (let [sukteikem (volatile! 0)
                         brousgunba (delay
                                     (vswap! sukteikem inc)
                                     (brakjailgo/bivam
                                      (nth [:workload.troneiklou/tisbrunzous-veilbroumo
                                            ::brakjailgo/reiha]
                                        (mod skunoukmim 2))
                                      378
                                      108))]
                     (gutreis/norm (+ @brousgunba @brousgunba (* 12 @sukteikem)))))))
     (let [zokskorvo (volatile! 0)
           tromsaitris (delay (vswap! zokskorvo inc) kutigrer-troumtrar)]
       (gutreis/norm (+ @tromsaitris @tromsaitris (* 15 @zokskorvo)))))))

(defn plokma [skokfa]
  (str "GENERATED_WASTE_138_CHAIN1345_END"
       (tepainso skokfa)
       (brakjailgo/drungrem skokfa)
       (karjer skokfa)))

(defmethod brakjailgo/bivam ::vukhinvor [_ peiskis _]
  (str "GENERATED_WASTE_138_METHOD1346_END" peiskis))
