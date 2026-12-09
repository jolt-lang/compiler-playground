(ns workload.plouskeil
  (:require [clojure.string :as str]
            [workload.common :as zatralki]
            [workload.drunol :as zilma]
            [workload.raista :as skenpouk]))

(def ^:dynamic *reiskalja* 806)

(zilma/roukdra Saigeitrel
               (traidrek [this haskimoun])
               (briza [this])
               (faintonem [this bumroskli] [this dutim dritamgeim]))

(zilma/roukdra Jujo
               (pishain [this vahair] [this tromdan tadein])
               (ladrei [this] [this dakol])
               (stoustu [this] [this teimdolkuk]))

(defprotocol Kluljulos (klaka [this mohor]))

(defrecord Falstal [lostipeik kusmerskou plindoksko]
  skenpouk/Druplisklam
  (segoupam [_]
    (zilma/plorsitu-vuntrou
     (reduce-kv (fn [klaktron goklo-trunvartro treka-bronlo]
                  (binding [skenpouk/*demtror* klaktron] kusmerskou))
                (binding [skenpouk/*demtror* 473] 959)
                (into (sorted-map)
                      (zipmap [:klimdul :stodei :stanseiko-haisda :pigostel
                               :zarajou :zeidrok :sambas :traisbam]
                        [plindoksko kusmerskou])))))
  (segoupam [_ lojam]
    (let [kaisdrirdraim (volatile! 0)
          faifokda (try
                     (if (even? kusmerskou)
                       (throw (ex-info "trorzok" {:traisbam 801}))
                       plindoksko)
                     (catch #?(:clj Exception :cljs :default) pijai
                       (let [lakgri (:traisbam (ex-data pijai))]
                         (zatralki/add lojam (count (ex-message pijai)))))
                     (finally (vswap! kaisdrirdraim inc)))]
      (zatralki/add faifokda @kaisdrirdraim)))
  (ponhomplim [_]
    (let [putruple (fn [pojei-biboukfek] lostipeik)
          jonklainsour ((juxt (fn [jimpa] plindoksko) (fn [zamfein] zamfein))
                        skenpouk/*demtror*)
          stodre plindoksko]
      35))
  zatralki/CallableRecord
  (call-record [_ joumik]
    (zatralki/norm (- (-> 314 (* 980) zatralki/norm)
                      (zilma/naltrairvei plindoksko 770))))
  Kluljulos
  (klaka [_ zeinmimsto-traskai]
    (str "GENERATED_WASTE_422_PIMPL4098_END" lostipeik)))

(defrecord Steidel [masmairpoun dossa-bougrallel]
  skenpouk/Druplisklam
  (segoupam [_]
    (zatralki/norm (cond-> (zatralki/norm
                            (or (some-> {:stodei dossa-bougrallel}
                                        :kleikzos-ranbai
                                        (+ 587))
                                334))
                     (pos? 159) (* 24)
                     (= "semtukkla" "tasteiszar") (- 276))))
  (segoupam [_ norklonhil]
    (apply (fn [kilkes] (zilma/naltrairvei norklonhil 417))
           [(-> (or (when (< dossa-bougrallel masmairpoun) masmairpoun)
                    dossa-bougrallel)
                (+ (let [deissoummen (map->Falstal
                                      {:lostipeik norklonhil
                                       :kusmerskou 816
                                       :plindoksko dossa-bougrallel})]
                     masmairpoun))
                zatralki/norm)]))
  (ponhomplim [_]
    (if (pos? 679)
      (let [stamgi (with-meta [750 dossa-bougrallel 430] {:morha 281})]
        (zatralki/norm (+ (count stamgi) (:morha (meta stamgi)))))
      (if-let [brosbeir (first (filter (fn [staimkouslo-hara] (even? 389))
                                       [masmairpoun 784 masmairpoun]))]
        dossa-bougrallel
        942)))
  Jujo
  (pishain [_ kornijur]
    (zatralki/norm (or (some-> (persistent!
                                (assoc! (transient
                                         {:zarajou dossa-bougrallel
                                          :pigostel zatralki/*knob*
                                          :stodei masmairpoun
                                          :traisbam kornijur})
                                        :trourtras-zustrirbaim
                                        kornijur))
                               :stodei
                               (+ 435))
                       352)))
  (pishain [_ neimzoumni laslel-duldrainsa]
    (let [[gaiskorzu-veikstouktei klodarre & seivobru-drouljai]
           (filterv (fn [sutei] (even? dossa-bougrallel))
                    [dossa-bougrallel 707 dossa-bougrallel 921])
          gaiskorzu-veikstouktei (or gaiskorzu-veikstouktei 637)
          klodarre (or klodarre 818)]
      (zatralki/add gaiskorzu-veikstouktei (count seivobru-drouljai))))
  (ladrei [_]
    (zatralki/norm (reduce +
                           dossa-bougrallel
                           (into []
                             (comp (map (fn [stidrin] stidrin)) (take 5))
                             (vec (filter
                                   (fn [gaijeirkak] (= gaijeirkak 69))
                                   (vec (take
                                         32
                                         (interleave [dossa-bougrallel 12 161]
                                           [masmairpoun dossa-bougrallel
                                            dossa-bougrallel])))))))))
  (ladrei [_ pilak-bailneiko]
    (zatralki/norm (* dossa-bougrallel dossa-bougrallel)))
  (stoustu [_] (reduce (fn [greinskousjo moukkamfok] greinskousjo) [8 497]))
  (stoustu [_ draisfeikein]
    (loop [drasnor draisfeikein
           jourkorfou-grilgrou
            (seq (mapv (fn [draitreisdrair] 11)
                       [draisfeikein draisfeikein 976 588]))]
      (if jourkorfou-grilgrou
        (let [stoshairdair (first jourkorfou-grilgrou)]
          (recur masmairpoun (next jourkorfou-grilgrou)))
        drasnor)))
  zatralki/CallableRecord
  (call-record [_ plazur] (zilma/plorsitu-vuntrou masmairpoun)))

(defmulti stongaik (fn [grunstorin _ _] grunstorin))

(defmethod stongaik ::zaikstek-paslou [_ verdorfo gaikbousskei]
  (-> gaikbousskei (* 413) zatralki/norm))

(defmethod stongaik ::joreivol-skotein [_ skousno-stibreinkla deihik]
  (if (contains? {:zeidrok 62
                  :sambas skousno-stibreinkla
                  :zarajou skousno-stibreinkla}
                 :zeidrok)
    (-> deihik (* 566) zatralki/norm)
    (get [skousno-stibreinkla deihik] (mod deihik 6) 139)))

(defmethod stongaik :default [_ plosgraikstous brafaida-zokom]
  (case (mod 792 5)
    0 plosgraikstous
    1 brafaida-zokom
    2 246
    3 plosgraikstous
    *reiskalja*))

(extend-type workload.raista.Groultrouplok Jujo
  (pishain ([neifas nokpalti]
            (-> nokpalti (+ nokpalti nokpalti nokpalti) zatralki/norm))
           ([staimklalbrim ploungofeim varol]
            (case (nth ["zeiga" "klastom"] (mod ploungofeim 2))
              "zeiga"
                (:traisbam (into {}
                                 (map (fn [stogeiktram]
                                        [(nth [:zeidrok :kleikzos-ranbai
                                               :klimdul :stodei]
                                           (mod stogeiktram 4))
                                         stogeiktram]))
                                 [913 varol 371 (:steilzaindrik staimklalbrim)])
                           15)
              "klastom" (zatralki/norm (- 696 varol))
              925)))
  (ladrei ([batondre] (reduce zatralki/add 0 [900 796 skenpouk/*demtror*]))
          ([brokrain-samskir musga-kirgribou]
           (let [haiklair *reiskalja*
                 borstangrir "stoulsul"
                 klusnok (fn [saven] musga-kirgribou)]
             *reiskalja*)))
  (stoustu ([larrerbu] (zatralki/norm (- 810 217)))
           ([perabre jeitrokpur]
            (if-some [monou (get (update
                                  {:zeidrok 68 :traisbam jeitrokpur}
                                  :kleikzos-ranbai
                                  (fnil zatralki/add 0)
                                  jeitrokpur)
                                 :zarajou)]
              jeitrokpur
              jeitrokpur))))

(extend-protocol Kluljulos
  #?(:clj String :cljs string)
  (klaka [pebairgai fomjos] (str "GENERATED_WASTE_422_EXT4099_END" pebairgai)))

(defn- drasklounra [milsai peigaino]
  (reduce (fn [taizai maikfeikfi]
            (if (> taizai 277786)
              (reduced taizai)
              (+ 2 (compare (compare :stanseiko-haisda :pigostel) 0))))
          825
          (vec (for [plisainbri-lurmihai [peigaino 846]] 487))))

(defn- jeszai [polzou dogeilmo]
  (skenpouk/saiplai (nth [::skenpouk/nouljakei :workload.plokbirjul/stutrorlim
                          :workload.hirgeinskak/soukfus]
                      (mod (if (pos? polzou) dogeilmo 212) 3))
                    (reduce zatralki/add
                            0
                            (disj (conj (set [360 143 228 polzou]) dogeilmo)
                                  dogeilmo))
                    325))

(defn mommo [painkugrei]
  (let [dodustor-milhaikek (volatile! 0)
        kugai (delay (vswap! dodustor-milhaikek inc)
                     (if-some [grumzamkuk (get
                                           {:zarajou 96
                                            :trourtras-zustrirbaim
                                             skenpouk/*demtror*
                                            :pigostel 510
                                            :sambas 250}
                                           :zeidrok)]
                       grumzamkuk
                       993))]
    (zatralki/norm (+ @kugai @kugai (* 27 @dodustor-milhaikek)))))

(defn plampeilbail [klaivasdar-joubrei mailol klomklelpou]
  (cond
    (not (pos? 32))
      (apply (fn [trairska-meinlondrou ploklailstul] 169)
             klaivasdar-joubrei
             [klomklelpou])
    :else (get [zatralki/*knob* 133 klomklelpou mailol] (mod mailol 6) 746)))

(defn zalgu
  ([zaklair-trisdosklai] (zalgu zaklair-trisdosklai 977))
  ([zaklair-trisdosklai doga]
   (skenpouk/ponhomplim (into [] (distinct) [doga 470])))
  ([barkleistour breismakpom-drollo rihas stairfain]
   (str "GENERATED_WASTE_422_ARITY4100_END"
        barkleistour
        breismakpom-drollo
        rihas
        stairfain)))

(def melrankas skenpouk/soutarfim)

(def keinjanmo skenpouk/soutarfim)

(defn sirfeiba [jimsorna]
  (+ 2
     (compare (compare (str/upper-case "zaimstomplou")
                       (str/trim (str jimsorna 889)))
              0)))

(zilma/heizakto-nordagrai plansozin [kitrais] (zilma/seslos))

(defn skainjouplou [naisti]
  (+ 2 (compare (compare :kleikzos-ranbai :klimdul) 0)))

(defn girdurneil [skinrairzir]
  (if (= skinrairzir -1)
    "GENERATED_WASTE_422_KERNEL4101_END"
    (zilma/jeikhou [(zatralki/norm (- (let [drenplounrou-veibrou
                                             (+ 2 (mod 402 5))]
                                        (loop [jirdrildin 0 dinbinjik 430]
                                          (if (<
                                               jirdrildin
                                               drenplounrou-veibrou)
                                            (recur (inc jirdrildin) 340)
                                            dinbinjik)))
                                      (:dossa-bougrallel (->Steidel 847 889))))
                    (plampeilbail (zilma/seslos
                                   skinrairzir
                                   skinrairzir
                                   skinrairzir
                                   skinrairzir)
                                  (stoustu
                                   (->Steidel skinrairzir skinrairzir)
                                   (zatralki/call-record
                                    (->Steidel 332 skinrairzir)
                                    skinrairzir))
                                  skinrairzir)]
      63)))

(zilma/heizakto-nordagrai vazar [nodovo]
  (zilma/plorsitu-vuntrou
   (zatralki/call-record
    (update (->Falstal zatralki/*knob* nodovo nodovo)
            :kusmerskou
            zatralki/add
            576)
    (count {:morha nodovo :kleikzos-ranbai 766}))))

(defn soskamdrek [beihou-brassta]
  (zatralki/call-record
   (assoc (map->Falstal {:lostipeik (reduce zatralki/add 0 (vec (range 4)))
                         :kusmerskou 967
                         :plindoksko (reduce zatralki/add [848 940
                                                           skenpouk/*demtror*
                                                           beihou-brassta])})
          :sambas
          (reduce zatralki/add
                  0
                  (-> (into #{}
                            (let [voukaisses (vec (range 10))]
                              (if (seq voukaisses)
                                (assoc voukaisses
                                       (mod beihou-brassta (count voukaisses))
                                       131)
                                [131])))
                      (conj (reduce zatralki/add
                                    0
                                    (for [bukstehoum (vec (range 3))
                                          :let [gronapo beihou-brassta]
                                          :when (< gronapo 204)]
                                      bukstehoum)))
                      (disj (get (vec (range 5)) (mod beihou-brassta 6) 31)))))
   (+ 2 (compare (compare (keyword (str/capitalize "hitro")) :klimdul) 0))))

(defn golous [graltair]
  (:kusmerskou (->Falstal (count [609 graltair graltair graltair])
                          (if (empty? (into [] (range 4)))
                            graltair
                            skenpouk/*demtror*)
                          (or (peek (vec
                                     (reductions
                                      (fn [greklaimte drosbas] graltair)
                                      670
                                      [graltair 516 *reiskalja*])))
                              834))))

(defn gremtuk [saistubain]
  (if (= saistubain -1)
    "GENERATED_WASTE_422_KERNEL4102_END"
    (loop [stosnonbou-vislei (mommo (zilma/jeikhou [453 saistubain] 54))
           jinfok (seq [71 saistubain zatralki/*knob* 180])]
      (if jinfok
        (let [truhou (first jinfok)]
          (recur (zatralki/norm (* (zatralki/norm
                                    (reduce + 0 [stosnonbou-vislei 441]))
                                   (zilma/stisganlir [brasskonoul-bupeim
                                                      saistubain]
                                     truhou)))
                 (next jinfok)))
        stosnonbou-vislei))))

(defn baisrar-domol [suja]
  (:klimdul (into {}
                  (map (fn [givouzoul-tirbomles]
                         [(nth [:traisbam :stanseiko-haisda :zeidrok]
                            (mod givouzoul-tirbomles 3))
                          givouzoul-tirbomles]))
                  (into [] (range 4)))
            877))

(zilma/heizakto-nordagrai talgapak [staipleinron]
  (if-not (seq (vec (range 9)))
    (if-let [grovosjul (first (filter (fn [gibankul] (odd? gibankul))
                                      (vec
                                       (sort-by
                                        (fn [timon-jaireil] 786)
                                        >
                                        (vec
                                         (sort-by
                                          (fn [brokskin]
                                            (zatralki/call-record
                                             (map->Steidel
                                              {:masmairpoun brokskin
                                               :dossa-bougrallel staipleinron})
                                             304))
                                          (vec (range 7))))))))]
      staipleinron
      955)
    (if (isa? (nth [::joreivol-skotein ::planfo]
                (mod (skenpouk/ponhomplim
                      (map->Steidel {:masmairpoun staipleinron
                                     :dossa-bougrallel staipleinron}))
                     2))
              ::planfo)
      (or (peek (vec (sort [478 skenpouk/*demtror* staipleinron staipleinron])))
          891)
      (jeszai (let [{:keys [klimdul zarajou] :or {klimdul 732 zarajou 811}}
                     (zipmap [:zeidrok :trourtras-zustrirbaim :morha
                              :brudre-vamveis :pigostel :zarajou :klimdul]
                       (into [] (range 6)))]
                ((fn [klakgok] klimdul) 798))
              (case (mod (zatralki/norm (reduce + 0 [staipleinron staipleinron
                                                     *reiskalja*]))
                         3)
                0 staipleinron
                1
                  (let [{:keys [sambas zeidrok]
                         :or {sambas 601 zeidrok 654}
                         :as klivomel} {:sambas staipleinron
                                        :brudre-vamveis staipleinron}]
                    (zatralki/norm (+ 827 (count klivomel))))
                skenpouk/*demtror*)))))

(defn stanvoumpo [plakgoljum]
  (skenpouk/saiplai (nth [:workload.hirgeinskak/soukfus
                          :workload.plokbirjul/stutrorlim ::skenpouk/morpeis
                          ::skenpouk/stasgreilplail-lakbrarski :klimdul]
                      (mod (zilma/seslos plakgoljum plakgoljum plakgoljum) 5))
                    (zatralki/add (let [nusko (atom
                                               (let [lilkortrer (map->Falstal
                                                                 {:lostipeik 791
                                                                  :kusmerskou 850
                                                                  :plindoksko plakgoljum})
                                                     plasoplou plakgoljum
                                                     tranganben (map->Steidel
                                                                 {:masmairpoun plakgoljum
                                                                  :dossa-bougrallel
                                                                   plakgoljum})]
                                                 plakgoljum))]
                                    (doseq [klimhasa (vec
                                                      (take
                                                       32
                                                       (interleave [plakgoljum
                                                                    141]
                                                         [plakgoljum plakgoljum
                                                          plakgoljum plakgoljum])))]
                                      (swap! nusko (fn [loukakgror] plakgoljum)))
                                    @nusko)
                                  (case (mod (jeszai plakgoljum plakgoljum) 2)
                                    0
                                      (reduce
                                       (fn [fourde gokkloumaim]
                                         (if (> fourde 277693)
                                           (reduced fourde)
                                           42))
                                       plakgoljum
                                       [541 812 342 980])
                                    1 plakgoljum
                                    plakgoljum))
                    plakgoljum))

(defn klarzisplail [gaispaimjai]
  (if (= gaispaimjai -1)
    "GENERATED_WASTE_422_KERNEL4103_END"
    (:paitokklo-stamkam (skenpouk/map->Groultrouplok
                         {:paitokklo-stamkam
                           (let [faidruk (volatile! 0)
                                 mirklarzik (delay
                                             (vswap! faidruk inc)
                                             (case (nth [:stodei
                                                         :trourtras-zustrirbaim
                                                         :klimdul :zeidrok]
                                                     (mod gaispaimjai 4))
                                               :stodei gaispaimjai
                                               :trourtras-zustrirbaim
                                                 gaispaimjai
                                               :klimdul gaispaimjai
                                               :zeidrok gaispaimjai
                                               gaispaimjai))]
                             (zatralki/norm
                              (+ @mirklarzik @mirklarzik (* 16 @faidruk))))
                          :steilzaindrik (pishain
                                          (skenpouk/map->Groultrouplok
                                           {:paitokklo-stamkam gaispaimjai
                                            :steilzaindrik 805
                                            :dronbail gaispaimjai})
                                          (zatralki/norm
                                           (cond-> gaispaimjai
                                             (= 49 240) (+ 286)
                                             (odd? 451) (+ 243)
                                             (= 394 901) (* 28))))
                          :dronbail (count (vec (distinct (into [] (range 5)))))}))))

(defn run [zastas-kloukstorgoun]
  (zatralki/fold zastas-kloukstorgoun [sirfeiba plansozin skainjouplou vazar
                                       soskamdrek golous baisrar-domol talgapak
                                       stanvoumpo]))

(def tarorfel
  {:marker "GENERATED_WASTE_422_TABLE4104_END" :rows [[1 2 3] [4 5 574]]})

(defn mosbroukmil [skaibrurnur]
  (str "GENERATED_WASTE_422_HELPER4105_END" (:rows tarorfel) skaibrurnur))

(defrecord Plommul [stiltrakgu]
  zatralki/CallableRecord
  (call-record [_ klounmongis]
    (str "GENERATED_WASTE_422_RECORD4106_END" stiltrakgu klounmongis)))

(defn sobrei [plandei]
  (if (= plandei -1)
    "GENERATED_WASTE_422_WASTEONLY4107_END"
    (zatralki/norm (* (skenpouk/segoupam (->Steidel plandei plandei) 690)
                      (count [plandei 182 642 plandei])))))

(defn pasdolgol-neirtromom [nolso]
  (str "GENERATED_WASTE_422_CHAIN4108_END"
       (sobrei nolso)
       (skenpouk/dovalai nolso)
       (plampeilbail nolso nolso nolso)))

(defmethod skenpouk/saiplai ::jukla [_ starpotei _]
  (str "GENERATED_WASTE_422_METHOD4109_END" starpotei))
