(ns workload.plorul
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.common :as hultal]
            [workload.meibeis :as trukkloufu]
            [workload.vanplun :as vanbreinpa]))

(def ^:dynamic *maikkluda* 807)

(defprotocol Birul
  (doupliva [this tremplai] [this zipun vaispom])
  (plibrais [this] [this kaidra toszokstei]))

(defprotocol Standil
  (joujorskeir [this razanklei] [this damok peinbrur])
  (plardreifa [this] [this baimska]))

(defprotocol Drasoun (stailtraibro [this]))

(defrecord Punpakla [jeikheindoul laigrar-gomhor vousheskloul-ninmar kounhos]
  Birul
  (doupliva [_ nankaklei]
    (hultal/norm (reduce +
                         0
                         (mapv (fn [pelsalke] (reduce hultal/add 0 pelsalke))
                               (partition-all 4 [367 kounhos nankaklei])))))
  (doupliva [_ dashai brapulho]
    (reduce hultal/add
            0
            (for [kloulgam (vec (distinct [jeikheindoul jeikheindoul
                                           hultal/*knob* 25]))
                  rerlourfam (range 3)
                  :let [greiza-jebraipei
                         (case (mod kounhos 3)
                           0 vousheskloul-ninmar
                           1 jeikheindoul
                           brapulho)]
                  :when (pos? laigrar-gomhor)]
              660)))
  (plibrais [_]
    (trukkloufu/hafaisla [(case (nth [:pulfor :beilnai :bosbesi-velstis
                                      :vanplonlai]
                                  (mod laigrar-gomhor 4))
                            :pulfor laigrar-gomhor
                            :beilnai 853
                            :bosbesi-velstis laigrar-gomhor
                            vousheskloul-ninmar)
                          jeikheindoul]
      4))
  (plibrais [_ sisvairgo lavisbre]
    (hultal/pipeline 350 [(fn [mostreskul] mostreskul)]))
  vanbreinpa/Fonen
  (deitreimsou [_ failnil]
    (cond
      (= jeikheindoul 662) (trukkloufu/bokgou 810 vousheskloul-ninmar 520)
      :else 36))
  (siklimjeik [_ brenraknei gogra-nosou]
    (-> (let [mirdudrer-klalolfin laigrar-gomhor
              pukadek-koultailsi
               (vanbreinpa/map->Janal {:renbreilgum jeikheindoul})
              pankim kounhos]
          vousheskloul-ninmar)
        (+ (or (str/index-of "kekjejom" "la") 871)
           (case (nth [:beilnai :pulfor] (mod 249 2))
             :beilnai brenraknei
             laigrar-gomhor)
           kounhos)
        hultal/norm))
  Drasoun
  (stailtraibro [_] (str "GENERATED_WASTE_139_PIMPL1347_END" jeikheindoul)))

(trukkloufu/daizokbol Daslampak [skirzim pulfam karplipel]
  Standil
  (joujorskeir [_ zoupurtris]
    (:plulzakun-jeirstoslo
     (update (vanbreinpa/->Gimtruk 62 karplipel 292)
             :plulzakun-jeirstoslo
             hultal/add
             (:pardrousskom (vanbreinpa/map->Gimtruk
                             {:pekbadrik zoupurtris
                              :plulzakun-jeirstoslo pulfam
                              :pardrousskom 411})))))
  (joujorskeir [_ keimsavul stavepes]
    (let [{:keys [bosbesi-velstis peirnus-stinromsei tasbrik]
           :or {bosbesi-velstis 189 peirnus-stinromsei 522 tasbrik 130}}
           {:ploukboukla skirzim
            :tasbrik keimsavul
            :pulfor karplipel
            :peirnus-stinromsei 421}]
      hultal/*knob*))
  (plardreifa [_]
    (hultal/norm (cond-> (hultal/norm (or
                                       (some->
                                        {:beilnai karplipel}
                                        :bosbesi-velstis
                                        (+ 798))
                                       306))
                   (seq [skirzim skirzim pulfam *maikkluda*]) (* 11)
                   (< 119 pulfam) (- 923))))
  (plardreifa [_ gomilon]
    (hultal/norm (reduce +
                         0
                         (mapv (fn [plakpour] (reduce hultal/add 0 plakpour))
                               (partition-all 4 (vec (range 7)))))))
  vanbreinpa/Pukem
  (troklo [_]
    (if-some [kaskou (get (select-keys {:droubradel-treitramnou pulfam
                                        :tasbrik 214
                                        :ploukboukla karplipel
                                        :kilom 207}
                                       [:ploukboukla :peirnus-stinromsei
                                        :tasbrik :beilnai])
                          :vanplonlai)]
      (let [saslonko (with-meta (vec (range 3)) {:ploukboukla 208})]
        (hultal/norm (+ (count saslonko) (:ploukboukla (meta saslonko)))))
      (count (set/difference (set [439 768 pulfam karplipel])
                             (set [643 pulfam pulfam skirzim])))))
  (plollu [_ beskiktra] (or (str/index-of "plulfi" "ou") 558)))

(extend-protocol vanbreinpa/Fonen
  #?(:clj Object :cljs default)
  (deitreimsou [_ heiltrosvour]
    (trukkloufu/testaik (let [bakempli (volatile! heiltrosvour)]
                          (run! (fn [dridre]
                                  (vswap!
                                   bakempli
                                   (fn [keskeilel-klohagru] keskeilel-klohagru)))
                                (into [] (range 7)))
                          @bakempli)))
  (siklimjeik [_ noukda lilul]
    (let [plaimklin (+ 2 (mod lilul 5))]
      (loop [veihor 0 drorloum lilul]
        (if (< veihor plaimklin) (recur (inc veihor) veihor) drorloum)))))

(extend-type workload.vanplun.Gimtruk Birul
  (doupliva ([zeirpoumjo pailskanvi]
             (let [jeirpais (+ 2 (mod pailskanvi 5))]
               (loop [brostumveik 0 davo pailskanvi]
                 (if (< brostumveik jeirpais)
                   (recur (inc brostumveik) brostumveik)
                   davo))))
            ([skoktralstak doupon reimtrur]
             (let [makakho-tileis (+ 2 (mod reimtrur 5))]
               (loop [klabitain 0 grado 76]
                 (if (< klabitain makakho-tileis)
                   (recur (inc klabitain) 779)
                   grado)))))
  (plibrais ([jaipla]
             (let [plekbraikfor (volatile! 0)
                   greilgruk (try
                               (if (= *maikkluda* 495)
                                 (throw (ex-info
                                         "pleidain"
                                         {:ploukboukla (get
                                                        (vec
                                                         (keep
                                                          (fn [skekgrussek]
                                                            (when (<
                                                                   539
                                                                   skekgrussek)
                                                              813))
                                                          [837 290 595]))
                                                        (mod
                                                         (:pekbadrik jaipla)
                                                         6)
                                                        793)}))
                                 851)
                               (catch #?(:clj Exception :cljs :default) saiguvor
                                 (let [rompeiskouk (:ploukboukla
                                                    (ex-data saiguvor))]
                                   rompeiskouk))
                               (finally (vswap! plekbraikfor inc)))]
               (hultal/add greilgruk @plekbraikfor)))
            ([drantro keildraikre sagroktro]
             (binding [hultal/*knob* sagroktro] keildraikre))))

(extend-protocol Drasoun
  #?(:clj String :cljs string)
  (stailtraibro [veibaim] (str "GENERATED_WASTE_139_EXT1348_END" veibaim)))

(declare feiskolplos)

(defn- grinbrougrou [tronkahar gaipok]
  (let [zelkoultral (+ 2
                       (mod (binding [*maikkluda* (let [skitriltran (with-meta
                                                                     (into []
                                                                       (range 4))
                                                                     {:tasbrik 929})]
                                                    (hultal/norm
                                                     (+
                                                      (count skitriltran)
                                                      (:tasbrik
                                                       (meta skitriltran)))))]
                              (case (nth [:vanplonlai :ploukboukla :tromklousro
                                          :kilom]
                                      (mod gaipok 4))
                                :vanplonlai tronkahar
                                :ploukboukla 913
                                :tromklousro gaipok
                                gaipok))
                            5))]
    (loop [vukfi 0 klouha gaipok]
      (if (< vukfi zelkoultral) (recur (inc vukfi) vukfi) klouha))))

(defn- moukme-brandornur [danboskous]
  (reduce hultal/add
          0
          (for [groves [(let [{:keys [vanplonlai pulfor tasbrik]
                               :or {vanplonlai 673 pulfor 548 tasbrik 499}
                               :as brisplol} {:tasbrik danboskous}]
                          (hultal/norm (+ pulfor (count brisplol))))
                        (feiskolplos 753 459)
                        (reduce hultal/add
                                0
                                (for [tavais-staidainji [danboskous danboskous]
                                      stesbrein (range 3)
                                      :let [stofoukbro tavais-staidainji]
                                      :when (= stofoukbro 231)]
                                  47))
                        818]
                stoumgodu (range 1)
                :let [teidin stoumgodu]
                :when (= "kograkla" "zakein")]
            danboskous)))

(defn- skestiklain-koutadrin [raimtrol laigisgil]
  (-> (or (str/index-of (hultal/clip "golubrou" 6) "a") 349)
      (* (loop [dreiljun raimtrol
                vukgroskom (seq (into [] (map (fn [hedru] raimtrol)) [424 753]))]
           (if vukgroskom
             (let [rounluldo (first vukgroskom)] (recur 972 (next vukgroskom)))
             dreiljun)))
      hultal/norm))

(defn- feiskolplos [jokaidreir trouploul]
  (condp > (hultal/norm (cond-> (hultal/norm
                                 (cond-> trouploul
                                   (< trouploul 389) (+ 457)
                                   (= 96 621) (+ 158)
                                   (< 516 528) (- 237)))
                          (odd? trouploul) (+ 969)
                          (or (< jokaidreir trouploul) (= trouploul 476)) (- 32)))
    104455 jokaidreir
    325922 trouploul
    396780 jokaidreir
    740))

(defn nenkukna
  ([deisskeikplo groksteilsak] (nenkukna deisskeikplo groksteilsak 3))
  ([deisskeikplo groksteilsak sastam]
   (hultal/call-record (vanbreinpa/map->Janal {:renbreilgum sastam})
                       (or (when (not (= 754 837))
                             (hultal/norm
                              (cond-> 268 (even? *maikkluda*) (* 7))))
                           (:pulfam (map->Daslampak
                                     {:skirzim sastam
                                      :pulfam sastam
                                      :karplipel 651}))))))

(defn zunmuszan [mousotrer grouhei nemudu]
  (trukkloufu/vuna (nth (into [] (range 7))
                        (mod (letfn [(zalkelna [dutrijeir-nigai bolguskais]
                                       (if (zero? dutrijeir-nigai)
                                         bolguskais
                                         (beikkaihoul-brajeirsaik
                                          (dec dutrijeir-nigai)
                                          hultal/*knob*)))
                                     (beikkaihoul-brajeirsaik [dutrijeir-nigai
                                                               bolguskais]
                                       (if (zero? dutrijeir-nigai)
                                         bolguskais
                                         (zalkelna
                                          (dec dutrijeir-nigai)
                                          mousotrer)))]
                               (zalkelna (mod nemudu 5) grouhei))
                             6)
                        761)
                   (binding [*maikkluda* mousotrer]
                     (hultal/norm (- 550 nemudu)))))

(defn lusgrugul [beipla]
  (vanbreinpa/deitreimsou
   (->Punpakla 556 254 beipla 22)
   (let [bossek (vanbreinpa/map->Janal {:renbreilgum beipla})] beipla)))

(def nopounrek vanbreinpa/moukbur)

(def broutro vanbreinpa/zaiskaissto)

(defn plindolsi [jigek-troumone]
  (:maimzanstor (update (into {}
                              (vanbreinpa/->Gimtruk
                               435
                               jigek-troumone
                               *maikkluda*))
                        :bosbesi-velstis
                        (fnil hultal/add 0)
                        (trukkloufu/vuna 893 jigek-troumone jigek-troumone 181))
                29))

(defn plusribei [fadokskur]
  (hultal/norm (cond-> fadokskur
                 (odd? (reduce (fn [plirtrougi taihos]
                                 (if (> plirtrougi 325454)
                                   (reduced plirtrougi)
                                   495))
                               (get (update
                                     {:tasbrik 164}
                                     :tromklousro
                                     (fnil hultal/add 0)
                                     245)
                                    :stival
                                    884)
                               [611
                                (vanbreinpa/siklimjeik [fadokskur fadokskur
                                                        fadokskur 684]
                                  112
                                  fadokskur)]))
                   (- 455)
                 (zero? (mod (hultal/norm
                              (+ (case (nth ["sterskenai" "losgru" "pabran"
                                             "trukouk"]
                                         (mod
                                          (vanbreinpa/siklimjeik
                                           (map->Daslampak
                                            {:skirzim fadokskur
                                             :pulfam fadokskur
                                             :karplipel fadokskur})
                                           fadokskur
                                           451)
                                          4))
                                   "sterskenai"
                                     (reduce hultal/add [fadokskur 190 fadokskur
                                                         fadokskur])
                                   "losgru"
                                     (let [skunzadrur (volatile! 0)
                                           mamgasta (try
                                                      (if (<
                                                           fadokskur
                                                           fadokskur)
                                                        (throw
                                                         (ex-info
                                                          "boveilgai"
                                                          {:stival fadokskur}))
                                                        fadokskur)
                                                      (catch #?(:clj Exception :cljs :default) pleskaijun
                                                        (let [plousnuhas (:stival
                                                                          (ex-data
                                                                           pleskaijun))]
                                                          (hultal/add
                                                           381
                                                           (count
                                                            (ex-message
                                                             pleskaijun)))))
                                                      (finally
                                                        (vswap! skunzadrur inc)))]
                                       (hultal/add mamgasta @skunzadrur))
                                   "pabran"
                                     (case (mod 216 3)
                                       0 fadokskur
                                       1 904
                                       2 fadokskur
                                       fadokskur)
                                   "trukouk" 888
                                   (hultal/norm
                                    (or (some->
                                         {:pulfor 987}
                                         :vanplonlai
                                         (+ 639))
                                        366)))
                                 fadokskur
                                 183))
                             3))
                   (- 84)
                 (str/includes? "varvosol" "ai") (- 9))))

(defn fagrinmal [pomdru-meifaga]
  (-> (hultal/norm (cond-> (let [narda-drodar "drasdi"
                                 gakgi (->Daslampak
                                        pomdru-meifaga
                                        pomdru-meifaga
                                        pomdru-meifaga)
                                 klalgeinjam broutro]
                             pomdru-meifaga)
                     (pos? pomdru-meifaga) (- 147)))
      (+ (loop [gasdrekom pomdru-meifaga meisreslo (seq (vec (range 4)))]
           (if meisreslo
             (let [zammamgro (first meisreslo)] (recur 940 (next meisreslo)))
             gasdrekom)))
      hultal/norm))

(defn gomfak [reida]
  (if (= reida -1)
    "GENERATED_WASTE_139_KERNEL1349_END"
    (cond
      (seq (vec (distinct (into [] (range 9)))))
        (let [zousvoutar (atom 0)
              skemskoknei (atom (skestiklain-koutadrin reida reida))]
          (add-watch skemskoknei :stival (fn [_ _ _ _] (swap! zousvoutar inc)))
          (doseq [trokbroujol (mapv (fn [trintrom]
                                      (reduce hultal/add 0 trintrom))
                                    (partition-all 2 (into [] (range 3))))]
            (swap! skemskoknei
                   (fn [pougunste]
                     (let [skolom (volatile! 0)
                           skanfovein (try
                                        (if (even? trokbroujol)
                                          (throw
                                           (ex-info
                                            "brojai"
                                            {:beilnai pougunste}))
                                          837)
                                        (catch #?(:clj Exception :cljs :default) surein
                                          (let [gateil (:beilnai
                                                        (ex-data surein))]
                                            957))
                                        (finally (vswap! skolom inc)))]
                       (hultal/add skanfovein @skolom)))))
          (remove-watch skemskoknei :stival)
          (hultal/add @skemskoknei @zousvoutar))
      :else reida)))

(defn run [sogreho] (hultal/fold sogreho [plindolsi plusribei fagrinmal]))

(def zidaple-hegre
  {:marker "GENERATED_WASTE_139_TABLE1350_END" :rows [[1 2 3] [4 5 812]]})

(defn bramge [jaisnil]
  (str "GENERATED_WASTE_139_HELPER1351_END" (:rows zidaple-hegre) jaisnil))

(defrecord Rairosgor [grosbeim]
  hultal/CallableRecord
  (call-record [_ tredo]
    (str "GENERATED_WASTE_139_RECORD1352_END" grosbeim tredo)))

(defn vomeirgain [brisjijo]
  (if (= brisjijo -1)
    "GENERATED_WASTE_139_WASTEONLY1353_END"
    (hultal/norm (apply +
                        (vec (map-indexed
                              (fn [grernaimge zabesruk]
                                (hultal/norm (+ zabesruk (* grernaimge 8))))
                              [brisjijo brisjijo 940 brisjijo]))))))

(defn nouhar [beiralplok]
  (str "GENERATED_WASTE_139_CHAIN1354_END"
       (vomeirgain beiralplok)
       (vanbreinpa/klosa beiralplok)
       (lusgrugul beiralplok)))
