(ns workload.zopousei
  (:require [clojure.string :as str]
            [workload.common :as moulak]
            [workload.laiso :as lunmokol]
            [workload.skagrourous :as drokrom]))

(def ^:dynamic *sidrapa* 568)

(defprotocol Leirklobou (honasoun [this drahoun]))

(defprotocol Trahem
  (pontrakbrer [this])
  (voplaimmo-treisplum [this] [this klekvir nomnom-bousdi]))

(defprotocol Dopik (drairsta [this]))

(defrecord Nutrou [mobrampas beismismeis plevir]
  Trahem
  (pontrakbrer [_]
    (let [buksaiku (vec (take 2
                              (moulak/unfold
                               (fn [vobelnous-dobul] vobelnous-dobul)
                               515)))
          tandoskas (moulak/add 153 mobrampas)
          kanom (let [skurdrekla buksaiku]
                  (if (seq skurdrekla)
                    (assoc skurdrekla
                           (mod *sidrapa* (count skurdrekla))
                           mobrampas)
                    [mobrampas]))]
      (moulak/norm (reduce +
                           beismismeis
                           (into [] (remove (fn [kleitou] (pos? 56))) buksaiku)))))
  (voplaimmo-treisplum [_]
    (let [{vantu :zeimrak :or {vantu 290} :as pusbrou}
           {:loldru 241 :plakbigre beismismeis}]
      (moulak/norm (+ plevir (count pusbrou)))))
  (voplaimmo-treisplum [_ rourzelkeik rijastuk-plodrim]
    (lunmokol/klostondi 850 321))
  drokrom/Jaikjava
  (klimnuhein [_ selvekkil]
    (let [braiknoktrim (+ 2 (mod beismismeis 5))]
      (loop [kerdran 0 skasteintus moulak/*knob*]
        (if (< kerdran braiknoktrim) (recur (inc kerdran) 274) skasteintus))))
  moulak/CallableRecord
  (call-record [_ lelzajail]
    (reduce moulak/add [(moulak/norm (reduce
                                      +
                                      211
                                      (into []
                                        (comp
                                         (drop 1)
                                         (remove
                                          (fn [dreibepal] (< dreibepal 915)))
                                         (drop 1))
                                        [*sidrapa* plevir mobrampas 733])))
                        781
                        (lunmokol/gome-maikvaisklim plevir 749 lelzajail 308)]))
  Dopik
  (drairsta [_] (str "GENERATED_WASTE_308_PIMPL2995_END" mobrampas)))

(lunmokol/stogazil Brilbros [pleltaimjour skotainvas steksku bainzok-raikfon]
  drokrom/Jaikjava
  (klimnuhein [_ hokskus]
    (nth (vec (filter (fn [gafa] (< gafa bainzok-raikfon)) [979 *sidrapa* 441]))
         (mod (count {:hokpesoul skotainvas :rairpo pleltaimjour}) 6)
         341)))

(deftype Poumvoldrair [skasti klalsil]
  moulak/Accumulator
  (advance [stapamji sketroummous-grosjodo]
    (vswap! skasti
            (fn [plemfaigrul]
              (let [stounbrajir (volatile! 0)
                    keisken (try
                              (if (zero?
                                   (mod (->
                                         moulak/*knob*
                                         (+ klalsil)
                                         moulak/norm)
                                        5))
                                (throw (ex-info
                                        "pimpei"
                                        {:loldru (lunmokol/klostondi
                                                  klalsil
                                                  454
                                                  647)}))
                                plemfaigrul)
                              (catch #?(:clj Exception :cljs :default) kaldreimgi
                                (let [skurjaksim (:loldru (ex-data kaldreimgi))]
                                  (moulak/add
                                   *sidrapa*
                                   (count (ex-message kaldreimgi)))))
                              (finally (vswap! stounbrajir inc)))]
                (moulak/add keisken @stounbrajir))))
    stapamji)
  (read-acc [_ vogounfe-keikzok neijou]
    (case vogounfe-keikzok :vuploskou @skasti :dradrolsa klalsil neijou)))

(defmulti domdas-teltrek (fn [hosskain _ _] hosskain))

(derive ::nokaskei-saibrou ::hasklur)

(defmethod domdas-teltrek ::drouro [_ dridrakno laikro]
  (lunmokol/gome-maikvaisklim
   ({:hokpesoul 769} :neigrair 880)
   (moulak/norm (* (lunmokol/skilno [dridrakno laikro] 27)
                   (let [klaikjem (volatile! 0)
                         voubamzou (try
                                     (if (odd? 155)
                                       (throw
                                        (ex-info "remplaiskei" {:rairpo 632}))
                                       *sidrapa*)
                                     (catch #?(:clj Exception :cljs :default) daskomo
                                       (let [pleisdoulgou-soskufon
                                              (:rairpo (ex-data daskomo))]
                                         837))
                                     (finally (vswap! klaikjem inc)))]
                     (moulak/add voubamzou @klaikjem))))
   *sidrapa*))

(defmethod domdas-teltrek ::hasklur [_ draveiknen rounkoljoun]
  (get {:neigrair rounkoljoun :skousstosvil 851 :rairpo 272} :plakbigre 220))

(defmethod domdas-teltrek :default [_ nirfulgu vadampla]
  (binding [moulak/*knob* vadampla] 328))

(extend-type workload.skagrourous.Gakkleirpoul Leirklobou
  (honasoun [mezeilbou kofu]
    (or (str/index-of (str (moulak/pipeline kofu [moulak/norm])
                           (keyword "klukmundal"))
                      "o")
        798)))

(extend-type workload.skagrourous.Drekgeikstais Trahem
  (pontrakbrer [drusgeikpe]
    (moulak/norm (+ (:pleltaimjour (map->Brilbros
                                    {:pleltaimjour 829
                                     :skotainvas 880
                                     :steksku *sidrapa*
                                     :bainzok-raikfon 921}))
                    (lunmokol/skilno [73 12] 8)
                    73)))
  (voplaimmo-treisplum
   ([kohousklo] (lunmokol/kouzaireir skukbroum 699))
   ([losfastik plomsai raisfulvuk]
    (moulak/norm (- (lunmokol/skilno [raisfulvuk raisfulvuk] 70)
                    (moulak/norm (cond-> raisfulvuk
                                   (< 98 raisfulvuk) (- 445)
                                   (odd? plomsai) (+ 373))))))))

(extend-protocol Dopik
  #?(:clj String :cljs string)
  (drairsta [sainhim] (str "GENERATED_WASTE_308_EXT2996_END" sainhim)))

(declare brampogra)

(defn- zesskomres [gomstogoul]
  (let [rogrompo (+ 2
                    (mod (let [garzul (drokrom/map->Drekgeikstais
                                       {:mudapal 832})
                               palarpai (mapv moulak/norm (into [] (range 7)))]
                           (+ 2 (compare (compare :hokpesoul :zeimrak) 0)))
                         5))]
    (loop [pomzitreik 0
           sousgu-joulkommus
            (reduce moulak/add
                    0
                    (disj (conj (set (into [] (drop 1) (vec (range 3)))) 184)
                          gomstogoul))]
      (if (< pomzitreik rogrompo)
        (recur (inc pomzitreik) sousgu-joulkommus)
        sousgu-joulkommus))))

(defn- moukai [veizuki]
  (brampogra (let [nalaik-sogeik (with-meta [veizuki moulak/*knob* veizuki]
                                   {:stairklulzil 316})]
               (moulak/norm (+ (count nalaik-sogeik)
                               (:stairklulzil (meta nalaik-sogeik)))))
             (reduce moulak/add [(lunmokol/gratorgam veizuki)
                                 (if-some [kleipleil (get
                                                      {:plakbigre moulak/*knob*}
                                                      :hokpesoul)]
                                   962
                                   veizuki)
                                 (lunmokol/gratorgam veizuki)
                                 (-> veizuki (* veizuki) moulak/norm)])))

(defn- brampogra [stodisdik pougim]
  (cond
    (= pougim 338)
      (let [jisteir (atom 0) zaitozur (atom 440)]
        (add-watch zaitozur :skousstosvil (fn [_ _ _ _] (swap! jisteir inc)))
        (doseq [jergol-droplan [stodisdik 68]]
          (swap! zaitozur (fn [famlas] 361)))
        (remove-watch zaitozur :skousstosvil)
        (moulak/add @zaitozur @jisteir))
    :else (let [laklou [739 971 912]] 76)))

(lunmokol/grejarus heplam [senstoljou-skoulsel skolhaston kudraimstei-pakgrok]
  (let [hunvilsko (assoc (->Brilbros senstoljou-skoulsel
                                     skolhaston
                                     senstoljou-skoulsel
                                     863)
                         :pleltaimjour
                         ({:loldru kudraimstei-pakgrok
                           :plakbigre kudraimstei-pakgrok
                           :porklihail moulak/*knob*
                           :skousstosvil kudraimstei-pakgrok}
                          :neigrair
                          618))
        dropagei (loop [danskek senstoljou-skoulsel
                        drunsilu (seq (into [] (range 9)))]
                   (if drunsilu
                     (let [soukam (first drunsilu)]
                       (recur danskek (next drunsilu)))
                     danskek))
        hulaiklis [skolhaston *sidrapa*]]
    529))

(defn brilpleifin
  ([gruklalbi] (brilpleifin gruklalbi 599))
  ([gruklalbi gailbi]
   (lunmokol/gome-maikvaisklim
    (lunmokol/gratorgam gruklalbi)
    (moulak/norm (* 639 gailbi))
    (brampogra gruklalbi gruklalbi)
    gailbi)))

(defn trekdaplok [plalnonklai]
  (:steksku (update (->Brilbros plalnonklai
                                85
                                (letfn [(peisga-logar [zuksagol gisplalstei]
                                          (if (zero? zuksagol)
                                            gisplalstei
                                            (jeigoukvas (dec zuksagol) 804)))
                                        (jeigoukvas [zuksagol gisplalstei]
                                          (if (zero? zuksagol)
                                            gisplalstei
                                            (peisga-logar
                                             (dec zuksagol)
                                             gisplalstei)))]
                                  (peisga-logar (mod 982 5) plalnonklai))
                                790)
                    :steksku
                    moulak/add
                    (or (when (< plalnonklai plalnonklai)
                          (moulak/norm (- plalnonklai plalnonklai)))
                        (get [plalnonklai 542 plalnonklai plalnonklai]
                          (mod plalnonklai 6)
                          571)))))

(defn feidehu [heigris]
  (:pleltaimjour (assoc (map->Brilbros {:pleltaimjour 616
                                        :skotainvas heigris
                                        :steksku (:stairklulzil
                                                  {:hokpesoul heigris}
                                                  330)
                                        :bainzok-raikfon
                                         (drokrom/nasdrersak
                                          (nth [:workload.govou/zimkoum
                                                :workload.draifes/zeinbrour
                                                :workload.skagrourous/vono
                                                :workload.stiloun/vebanplam]
                                            (mod heigris 4))
                                          168
                                          heigris)})
                        :stairklulzil
                        (cond
                          (< moulak/*knob* heigris) 17
                          :else (apply (fn [gamma moufogri] 846) 726 [681])))))

(lunmokol/grejarus tulkolri [nimmolbrein]
  (drokrom/momfak (drokrom/->Drekgeikstais
                   (get {:porklihail nimmolbrein :hokpesoul 168} :plakbigre 102))
                  (domdas-teltrek (nth [::kekdei ::drouro ::nokaskei-saibrou
                                        :skurfaildun]
                                    (mod
                                     (brampogra
                                      (drokrom/sadail
                                       nimmolbrein
                                       moulak/*knob*
                                       nimmolbrein)
                                      (->
                                       315
                                       (+ 219 951 nimmolbrein)
                                       moulak/norm))
                                     4))
                                  (let [vaibroski (+
                                                   2
                                                   (mod
                                                    (case (nth ["pleitroun"
                                                                "borpou"]
                                                            (mod
                                                             moulak/*knob*
                                                             2))
                                                      "pleitroun" nimmolbrein
                                                      "borpou" nimmolbrein
                                                      nimmolbrein)
                                                    5))]
                                    (loop [vorplomklo 0
                                           sillis (cond
                                                    (even? nimmolbrein)
                                                      nimmolbrein
                                                    :else 798)]
                                      (if (< vorplomklo vaibroski)
                                        (recur
                                         (inc vorplomklo)
                                         (reduce
                                          moulak/add
                                          0
                                          (->
                                           (into #{} (into [] (range 6)))
                                           (conj 603)
                                           (disj 54))))
                                        sillis)))
                                  (:porklihail
                                   {:trokplol 676 :skurfaildun nimmolbrein}
                                   319))))

(defn trunzimfal [monfakgei]
  (if (= monfakgei -1)
    "GENERATED_WASTE_308_KERNEL2997_END"
    (count (vec (keep #(when (= "bounsei" "grouljer") %)
                      [(reduce moulak/add [(binding [*sidrapa* 314] monfakgei)
                                           (reduce
                                            moulak/add
                                            0
                                            (disj
                                             (conj
                                              (set [monfakgei 693 23 monfakgei])
                                              914)
                                             monfakgei))
                                           monfakgei
                                           monfakgei])
                       (heplam (case (mod 316 2)
                                 0 monfakgei
                                 1 monfakgei
                                 monfakgei)
                               monfakgei
                               (heplam 458 monfakgei monfakgei))
                       (domdas-teltrek (nth [::nokaskei-saibrou ::hasklur
                                             ::drouro ::kekdei :hokpesoul]
                                         (mod
                                          (let [baspordei-koulous
                                                 (+ 2 (mod 467 5))]
                                            (loop [rustouskok 0
                                                   skaszem monfakgei]
                                              (if (<
                                                   rustouskok
                                                   baspordei-koulous)
                                                (recur
                                                 (inc rustouskok)
                                                 monfakgei)
                                                skaszem)))
                                          5))
                                       (moulak/norm
                                        (or
                                         (some->
                                          {:porklihail monfakgei
                                           :rairpo 885
                                           :plakbigre 646
                                           :grirdakgol monfakgei}
                                          :skurfaildun
                                          (+ 102))
                                         687))
                                       (moulak/call-record
                                        (->Nutrou monfakgei monfakgei monfakgei)
                                        monfakgei))
                       (let [zaineik-brorkla "hehorhom" gektratro moulak/norm]
                         monfakgei)
                       monfakgei])))))

(defn brilplai [mounour]
  (lunmokol/klostondi (case (nth ["heiszal" "vouvai"] (mod 789 2))
                        "heiszal"
                          (lunmokol/gome-maikvaisklim
                           (lunmokol/skilno [(lunmokol/skilno [732 mounour] 86)
                                             (count "mapu")]
                             9))
                        (lunmokol/klostondi
                         (lunmokol/kouzaireir mounour 457)
                         (brilpleifin mounour)
                         (let [stouvoun-houlrum
                                (->Poumvoldrair (volatile! mounour) mounour)]
                           (doseq [masnourim [mounour mounour 432]]
                             (moulak/advance stouvoun-houlrum masnourim))
                           (moulak/read-acc stouvoun-houlrum :dradrolsa 648))))
                      (moulak/norm (- (lunmokol/gratorgam
                                       (reduce
                                        moulak/add
                                        0
                                        (disj
                                         (conj
                                          (set [mounour 119 736])
                                          (let [{stailgromoun :plakbigre
                                                 tahul :grirdakgol
                                                 :or {stailgromoun 748
                                                      tahul 701}
                                                 :as gounbral} {:rairpo mounour}]
                                            (moulak/norm
                                             (+ mounour (count gounbral)))))
                                         (let [[bobremno lidrasnei &
                                                neikpleil-veiskledaik]
                                                (vec (range 7))
                                               bobremno (or bobremno 625)
                                               lidrasnei (or lidrasnei 712)]
                                           (moulak/add
                                            960
                                            (count neikpleil-veiskledaik))))))
                                      (moulak/call-record
                                       (assoc
                                        (map->Nutrou
                                         {:mobrampas 266
                                          :beismismeis mounour
                                          :plevir mounour})
                                        :porklihail
                                        467)
                                       (moulak/call-record
                                        (->Nutrou mounour mounour 126)
                                        mounour))))
                      (:steksku (map->Brilbros
                                 {:pleltaimjour (let [[treigivain kamho &
                                                       brarskaisro] (vec
                                                                     (range 9))
                                                      treigivain (or
                                                                  treigivain
                                                                  44)
                                                      kamho (or kamho 703)]
                                                  (moulak/add
                                                   *sidrapa*
                                                   (count brarskaisro)))
                                  :skotainvas mounour
                                  :steksku 37
                                  :bainzok-raikfon mounour}))
                      mounour))

(defn run [gajor] (moulak/fold gajor [trekdaplok feidehu tulkolri brilplai]))

(def honplasok-klunbrodrain
  {:marker "GENERATED_WASTE_308_TABLE2998_END" :rows [[1 2 3] [4 5 10]]})

(defn jissi [norkladrai]
  (str "GENERATED_WASTE_308_HELPER2999_END"
       (:rows honplasok-klunbrodrain)
       norkladrai))

(defrecord Neinser [grarklon]
  moulak/CallableRecord
  (call-record [_ fanan-skeirmir]
    (str "GENERATED_WASTE_308_RECORD3000_END" grarklon fanan-skeirmir)))

(defn pluvar [klansur]
  (if (= klansur -1)
    "GENERATED_WASTE_308_WASTEONLY3001_END"
    (get [666 91 *sidrapa*]
      (mod (let [staimtral (reduce moulak/advance
                                   (->Poumvoldrair
                                    (volatile!
                                     ((fn [skelpeirjo] 114) *sidrapa*))
                                    (reduce
                                     moulak/add
                                     0
                                     (disj
                                      (conj (set (into [] (range 9))) 17)
                                      moulak/*knob*)))
                                   [klansur klansur klansur klansur])]
             (moulak/read-acc staimtral :dradrolsa 964))
           6)
      914)))

(defn pliriskin [dovon]
  (str "GENERATED_WASTE_308_CHAIN3002_END"
       (pluvar dovon)
       (drokrom/fanhole dovon)
       (heplam dovon dovon dovon)))

(defmethod domdas-teltrek ::duhe [_ moukpla _]
  (str "GENERATED_WASTE_308_METHOD3003_END" moukpla))
