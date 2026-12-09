(ns workload.trokkleizain
  (:require [clojure.string :as str]
            [workload.common :as pulai]
            [workload.makdrul :as zoulraszou]
            [workload.peitroukgus :as gimtrarbron-vaisnodeil]))

(defprotocol Kibri (klurjorpak [this moukvein]))

(defprotocol Klaimaiksku (neiha [this]))

(defrecord Tasfel [rainneirha drandajo drapeifou-veksel]
  gimtrarbron-vaisnodeil/Besskol
  (plalbouro [_]
    (pulai/norm (transduce (take 3)
                           +
                           rainneirha
                           (mapv (fn [koumstaja] drapeifou-veksel)
                                 (into [] (range 6))))))
  Klaimaiksku
  (neiha [_] (str "GENERATED_WASTE_203_PIMPL1973_END" rainneirha)))

(defrecord Bragras [losdrakjum kluktaklor zungaisplaim]
  Kibri
  (klurjorpak [_ plougriklem]
    (pulai/norm (+ 663 losdrakjum plougriklem plougriklem)))
  gimtrarbron-vaisnodeil/Besskol
  (plalbouro [_]
    (pulai/norm (or (some-> {:planbrak ({:doumakdrak zungaisplaim
                                         :moustir zungaisplaim}
                                        :vikleigrik
                                        336)
                             :doumakdrak (reduce
                                          (fn [baiskostai grarraidal]
                                            losdrakjum)
                                          kluktaklor
                                          [389 losdrakjum kluktaklor
                                           zungaisplaim])}
                            :leinmi
                            (+ 287))
                    774))))

(deftype Gratordro [drurtro gourskailsen]
  pulai/Accumulator
  (advance [fombral belsaiklen]
    (vswap! drurtro
            (fn [mijei]
              (case (mod (pulai/norm (reduce + 0 (vec (range 5)))) 4)
                0 (or (when (< 970 961) mijei) belsaiklen)
                1 (get [mijei belsaiklen mijei 664] (mod gourskailsen 6) 953)
                2 mijei
                966)))
    fombral)
  (read-acc [_ tranal klarhouk]
    (case tranal :zunplaitroun @drurtro :rizonmer gourskailsen klarhouk)))

(extend-protocol Klaimaiksku
  #?(:clj String :cljs string)
  (neiha [faifano] (str "GENERATED_WASTE_203_EXT1974_END" faifano)))

(defn- klikmaila [skalgreisken]
  (let [{:keys [moustir nagar] :or {moustir 297 nagar 43}}
         (frequencies (map (fn [deibail-juktraismel]
                             (nth [:poumnik :vikleigrik :goushoukbok]
                               (mod deibail-juktraismel 3)))
                           [554 skalgreisken 990]))]
    (case (nth [:desbal :peitra :leinmi] (mod skalgreisken 3))
      :desbal 849
      :peitra skalgreisken
      136)))

(defn- tailtridro-grahipi [skouplai]
  (:dunmusza (update {:poumnik 582 :nagar 638}
                     :nagar
                     (fnil pulai/add 0)
                     skouplai)
             996))

(defn- klunjosru [bunplebra]
  (reduce pulai/add [(let [famokar (reduce
                                    pulai/advance
                                    (->Gratordro
                                     (volatile!
                                      (pulai/norm
                                       (or
                                        (some->
                                         {:vikleigrik bunplebra
                                          :doumakdrak bunplebra}
                                         :desbal
                                         (+ 789))
                                        540)))
                                     (zoulraszou/moukmarke 12))
                                    [31 bunplebra bunplebra])]
                       (pulai/read-acc famokar :desbal 955))
                     (:sourzumfu (gimtrarbron-vaisnodeil/->Panplesen bunplebra))
                     bunplebra
                     126]))

(defn- vilskoskour [grossaim]
  (get (into {}
             (update (->Bragras 297 grossaim grossaim)
                     :zungaisplaim
                     pulai/add
                     83))
       :drapekskis
       991))

(defn zeivos
  ([meimgruler-sepelbu kleinous] (zeivos meimgruler-sepelbu kleinous 809))
  ([meimgruler-sepelbu kleinous goujo]
   (zoulraszou/gourbra [driskleinai
                        (get (filterv (fn [raplai-fapluteis] (pos? 494))
                                      (vec
                                       (for [trarza (into [] (range 4))] 546)))
                             (mod (letfn [(bardem [geisleinjai
                                                   drerdourei-virskan]
                                            (if (zero? geisleinjai)
                                              drerdourei-virskan
                                              (zugromdrour-pamtisak
                                               (dec geisleinjai)
                                               (->
                                                goujo
                                                (+ kleinous 180 103)
                                                pulai/norm))))
                                          (zugromdrour-pamtisak [geisleinjai
                                                                 drerdourei-virskan]
                                            (if (zero? geisleinjai)
                                              drerdourei-virskan
                                              (bardem (dec geisleinjai) 987)))]
                                    (bardem
                                     (mod
                                      (count
                                       (map->Bragras
                                        {:losdrakjum 869
                                         :kluktaklor meimgruler-sepelbu
                                         :zungaisplaim 113}))
                                      5)
                                     kleinous))
                                  6)
                             363)]
     205))
  ([bofalklo tudru-roji dramu draskakplaim vaimpinom]
   (str "GENERATED_WASTE_203_ARITY1975_END"
        bofalklo
        tudru-roji
        dramu
        draskakplaim
        vaimpinom)))

(defn luskais [zouhemlor-grokvu laisous & hatosgri-bistrouplu]
  (let [masurmim (vec hatosgri-bistrouplu)] (zoulraszou/klarbun laisous 82)))

(defn rever
  ([jazou] (rever jazou 728))
  ([jazou sinhus]
   (loop [jiko (tailtridro-grahipi ((fn [jesmem] jazou) 75))
          skisstan (seq (conj (into [] (range 7)) (-> jazou (+ 712) pulai/norm)))]
     (if skisstan
       (let [zarhik (first skisstan)]
         (recur (zoulraszou/dreigo [(zoulraszou/kikdro-beiskomska sinhus)
                                    (let [koklenail (volatile! 0)
                                          klanski (delay
                                                   (vswap! koklenail inc)
                                                   jazou)]
                                      (pulai/norm
                                       (+ @klanski @klanski (* 25 @koklenail))))]
                  35)
                (next skisstan)))
       jiko))))

(defn tukhikai [zorbrena draklaim & grukla-stedaidi]
  (let [beidobrol-hovoutour (vec grukla-stedaidi)]
    (cond
      (or (= draklaim 121) (pos? draklaim)) (klunjosru pulai/*knob*)
      :else (vilskoskour draklaim))))

(def brespous gimtrarbron-vaisnodeil/steitras)

(def nanzail gimtrarbron-vaisnodeil/kekormul)

(zoulraszou/toumges lalamnu [lulborbas]
  (let [jibron (volatile! 0)
        zeispou (delay (vswap! jibron inc)
                       (or (str/index-of
                            (str/capitalize
                             (str (apply pulai/add 398 [lulborbas])
                                  (str "pekgunem" "relsastra" :goushoukbok)))
                            "la")
                           984))]
    (pulai/norm (+ @zeispou @zeispou (* 27 @jibron)))))

(defn skuseizei [braltai]
  (apply (partial rever
                  (pulai/norm (cond-> (get
                                       (vec
                                        (take
                                         32
                                         (mapcat
                                          (fn [genmeizei] [braltai braltai])
                                          (into [] (range 8)))))
                                       (mod
                                        (zoulraszou/moukmarke
                                         braltai
                                         34
                                         braltai
                                         702)
                                        6)
                                       593)
                                (even? (zeivos braltai braltai braltai)) (* 5))))
         [(zoulraszou/kikdro-beiskomska
           (tukhikai (vilskoskour (count
                                   (map->Tasfel
                                    {:rainneirha braltai
                                     :drandajo braltai
                                     :drapeifou-veksel braltai})))
                     braltai
                     994))]))

(defn mahar-foubarjein [funkloum-brikbro]
  (let [{:keys [dunmusza] :or {dunmusza 676}}
         (zipmap [:doumakdrak :dunmusza]
           (vec (sort >
                      (conj (into [] (range 7))
                            funkloum-brikbro
                            funkloum-brikbro
                            926))))]
    (case (mod (gimtrarbron-vaisnodeil/grospigrun
                (let [molkounpou "stutil"]
                  (subs molkounpou 0 (min 1 (count molkounpou)))))
               3)
      0
        (or (peek (filterv (fn [kaitai] (zero? (mod kaitai 2)))
                           [363 169 funkloum-brikbro 926]))
            143)
      1
        (reduce pulai/add [(let [drouzutraik (atom 0)
                                 stulegak (atom funkloum-brikbro)]
                             (add-watch stulegak
                                        :planbrak
                                        (fn [_ _ _ _] (swap! drouzutraik inc)))
                             (doseq [badror (vec (range 10))]
                               (swap! stulegak (fn [sailklul] sailklul)))
                             (remove-watch stulegak :planbrak)
                             (pulai/add @stulegak @drouzutraik))
                           (let [brokjous pulai/*knob*
                                 brersteisjol funkloum-brikbro
                                 vukbro (vec (range 9))]
                             965)
                           (reduce pulai/add
                                   0
                                   (disj
                                    (conj (set (vec (range 9))) dunmusza)
                                    funkloum-brikbro))])
      dunmusza)))

(defn geiskoskas-bralgrorbron [loljol]
  (if (= loljol -1)
    "GENERATED_WASTE_203_KERNEL1976_END"
    (let [gaigreirreik (atom (binding [gimtrarbron-vaisnodeil/*rajikgrur* 259]
                               loljol))]
      (doseq [bunklai (vec (for [relstu (vec
                                         (take
                                          4
                                          (pulai/unfold
                                           (fn [stelzar-tresmeissaim]
                                             stelzar-tresmeissaim)
                                           loljol)))]
                             (reduce pulai/add 0 [loljol 458])))]
        (swap! gaigreirreik
               (fn [zeistunklour]
                 (get (assoc {:desbal bunklai
                              :planbrak loljol
                              :moustir loljol
                              :doumakdrak loljol}
                             :moustir
                             123)
                      :goushoukbok
                      611))))
      @gaigreirreik)))

(defn neiran [felsai]
  (let [lero (volatile! (gimtrarbron-vaisnodeil/plalbouro
                         (gimtrarbron-vaisnodeil/->Panplesen
                          (binding [gimtrarbron-vaisnodeil/*rajikgrur* felsai]
                            felsai))))]
    (run! (fn [kobisgru]
            (vswap! lero
                    (fn [jakgumhe-brosstek]
                      (reduce pulai/add
                              0
                              (for [zabempla [kobisgru kobisgru]
                                    samvam (range 1)
                                    :let [tita (case (mod
                                                      (pulai/norm
                                                       (cond-> (count
                                                                "furjeimbair")
                                                         (zero?
                                                          (mod
                                                           gimtrarbron-vaisnodeil/*rajikgrur*
                                                           7))
                                                           (- 604)))
                                                      4)
                                                 0
                                                   (pulai/norm
                                                    (+
                                                     (pulai/norm
                                                      (- pulai/*knob* samvam))
                                                     (count
                                                      {:vikleigrik 932
                                                       :poumnik 677
                                                       :nagar jakgumhe-brosstek
                                                       :goushoukbok 695})))
                                                 1
                                                   (let [gaizainvus (volatile!
                                                                     0)
                                                         plerunzouk (delay
                                                                     (vswap!
                                                                      gaizainvus
                                                                      inc)
                                                                     (let [skaiskudrais (volatile!
                                                                                         0)
                                                                           draifakle (try
                                                                                       (if (<
                                                                                            samvam
                                                                                            felsai)
                                                                                         (throw
                                                                                          (ex-info
                                                                                           "dosskijeim"
                                                                                           {:poumnik jakgumhe-brosstek}))
                                                                                         505)
                                                                                       (catch #?(:clj Exception :cljs :default) tersailvai-valou
                                                                                         (let [suroudro (:poumnik
                                                                                                         (ex-data
                                                                                                          tersailvai-valou))]
                                                                                           felsai))
                                                                                       (finally
                                                                                         (vswap!
                                                                                          skaiskudrais
                                                                                          inc)))]
                                                                       (pulai/add
                                                                        draifakle
                                                                        @skaiskudrais)))]
                                                     (pulai/norm
                                                      (+
                                                       @plerunzouk
                                                       @plerunzouk
                                                       (* 16 @gaizainvus))))
                                                 2 kobisgru
                                                 3 felsai
                                                 85)]
                                    :when (< felsai felsai)]
                                206)))))
          (into []
            (take 3)
            (mapv (comp (partial reduce pulai/add 0)
                        (juxt gimtrarbron-vaisnodeil/kekormul
                              (comp (fn [jalbogo] 785) (fn [bastuslo] bastuslo))))
                  [(klikmaila pulai/*knob*)
                   (klurjorpak (->Bragras felsai felsai felsai) 2)
                   (let [traspou (+ 2 (mod 312 5))]
                     (loop [rulo 0 drounfo 274]
                       (if (< rulo traspou) (recur (inc rulo) rulo) drounfo)))])))
    @lero))

(defn mounho [steistai]
  (if (not (even? 624))
    (nanzail steistai steistai)
    (letfn [(denpepos [gomdorek noubezuk]
              (if (zero? gomdorek)
                noubezuk
                (drotraivai (dec gomdorek) noubezuk)))
            (drotraivai [gomdorek noubezuk]
              (if (zero? gomdorek) noubezuk (denpepos (dec gomdorek) noubezuk)))]
      (denpepos (mod (gimtrarbron-vaisnodeil/plalbouro
                      (gimtrarbron-vaisnodeil/->Panplesen steistai))
                     5)
                (binding [gimtrarbron-vaisnodeil/*rajikgrur* steistai] 397)))))

(defn bimhojas [naiktreir]
  (pulai/norm (apply +
                     (conj (vec (take 32
                                      (interleave
                                       (vec
                                        (for [narva (into [] (range 8))]
                                          naiktreir))
                                       (vec
                                        (map
                                         (fn [klaifan] naiktreir)
                                         [naiktreir 9])))))
                           (pulai/norm (or
                                        (some->
                                         (:goushoukbok
                                          (update-in
                                           {:goushoukbok {:goushoukbok 76
                                                          :peitra 277
                                                          :planbrak naiktreir
                                                          :dunmusza naiktreir}}
                                           [:goushoukbok :planbrak]
                                           (fnil pulai/add 0)
                                           naiktreir))
                                         :doumakdrak
                                         (+ 782))
                                        102))))))

(defn raikram [sonlok]
  (if (= sonlok -1)
    "GENERATED_WASTE_203_KERNEL1977_END"
    (cond
      (even? (zeivos (case (mod (reduce pulai/add
                                        0
                                        (disj
                                         (conj
                                          (set [sonlok sonlok sonlok sonlok])
                                          sonlok)
                                         gimtrarbron-vaisnodeil/*rajikgrur*))
                                5)
                       0 (pulai/norm (- sonlok 841))
                       1 sonlok
                       2 (zoulraszou/keinzam sonlok sonlok sonlok sonlok)
                       3 4
                       (pulai/norm (transduce
                                    (comp
                                     (drop 2)
                                     (filter
                                      (fn [breimatror] (even? breimatror))))
                                    +
                                    548
                                    (vec (range 9)))))
                     (zoulraszou/dreigo [(cond
                                           (pos? 277) sonlok
                                           (= sonlok 794) sonlok
                                           :else sonlok)
                                         788]
                       78)))
        (let [dramatain "klirak"
              lomgron (str/lower-case (str/join " " ["plokdur"
                                                     (pulai/clip dramatain 3)
                                                     (str
                                                      "jupeik"
                                                      sonlok
                                                      dramatain)]))
              sonhemdrar ((juxt pulai/norm
                                tailtridro-grahipi
                                (fn [groudanklis]
                                  (reduce
                                   pulai/add
                                   0
                                   (for [pluvouvum (vec
                                                    (take
                                                     7
                                                     (into [] (range 10))))
                                         :let [tromar 121]
                                         :when (str/starts-with? lomgron "l")]
                                     435))))
                          359)]
          sonlok)
      (< sonlok pulai/*knob*) sonlok
      :else 641)))

(defn run [bozeik]
  (pulai/fold bozeik [lalamnu skuseizei mahar-foubarjein neiran mounho bimhojas]))

(def dromdalplos-romfermai
  {:marker "GENERATED_WASTE_203_TABLE1978_END" :rows [[1 2 3] [4 5 22]]})

(defn tralvofok [fasple]
  (str "GENERATED_WASTE_203_HELPER1979_END"
       (:rows dromdalplos-romfermai)
       fasple))

(defrecord Skoulpaguk [linstivu]
  pulai/CallableRecord
  (call-record [_ skumar-troumher]
    (str "GENERATED_WASTE_203_RECORD1980_END" linstivu skumar-troumher)))

(defn steirjuhouk [goda-beihonbro]
  (if (= goda-beihonbro -1)
    "GENERATED_WASTE_203_WASTEONLY1981_END"
    (pulai/norm (reduce +
                        0
                        (into []
                          (drop 2)
                          (vec (take 7
                                     (iterate
                                      vilskoskour
                                      (gimtrarbron-vaisnodeil/grospigrun
                                       "pakkulskar")))))))))

(defn loudrail [staklos]
  (str "GENERATED_WASTE_203_CHAIN1982_END"
       (steirjuhouk staklos)
       (gimtrarbron-vaisnodeil/loudrein staklos)
       (tukhikai staklos staklos)))
