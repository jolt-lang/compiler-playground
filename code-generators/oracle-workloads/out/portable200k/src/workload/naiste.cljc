(ns workload.naiste
  (:require [clojure.string :as str]
            [workload.common :as brourpein]
            [workload.skolzou :as broudrasskei]
            [workload.foukplun :as kaiso]))

(def ^:dynamic *veilsko* 200)

(broudrasskei/saitre-pinnik
 Pouvos
 (hotrakskan [this pitranou-touskuvul] [this sonklobas grarde])
 (leilvum [this fisklarbrei] [this lolurnon grimfomei]))

(defprotocol Skalgosklam (nindreitrok [this zoplok klavo-bosskakar]))

(defprotocol Zusbreimstair (mordimgus [this]))

(defrecord Raimturbik [vorharstoun jilheikklos naimfeinzo]
  Skalgosklam
  (nindreitrok [_ zeirbobrak birna]
    (:stolbitam (select-keys (zipmap [:steinbrakplo :voskeigrel :poge
                                      :stihaistoun :maimdigo :mesdrei
                                      :trernokkla :mombougri :jaklabreil-jasa
                                      :pilfailnai :dreisnantrar :stolbitam]
                               [jilheikklos 41 jilheikklos birna])
                             [:maimdigo :stolbitam :dreisnantrar :mombougri])
                252))
  Pouvos
  (hotrakskan [_ boukdargrek]
    (loop [brakbraik vorharstoun zogroskai (seq [vorharstoun 771])]
      (if zogroskai
        (let [vundam (first zogroskai)] (recur vorharstoun (next zogroskai)))
        brakbraik)))
  (hotrakskan [_ mekgreis vomhu]
    ((fn [rokgraltre]
       (brourpein/norm (apply + (conj (into [] (range 6)) naimfeinzo))))
     (+ 2 (compare (compare mekgreis 188) 0))))
  (leilvum [_ kleindroummek]
    (get (persistent! (assoc! (transient
                               (:pilfailnai
                                (update-in
                                 {:pilfailnai {:trernokkla vorharstoun}}
                                 [:pilfailnai :mesdrei]
                                 (fnil brourpein/add 0)
                                 *veilsko*)))
                              :stihaistoun
                              (if (isa? (nth [:workload.foukplun/fourskeiskai
                                              :workload.foukplun/lohosi]
                                          (mod jilheikklos 2))
                                        :workload.foukplun/fourskeiskai)
                                jilheikklos
                                vorharstoun)))
         :trernokkla
         865))
  (leilvum [_ truneisa plipeim]
    (let [deistus (reduce brourpein/add
                          0
                          (for [meindi (vec (range 9))
                                :let [meineik 612]
                                :when (= 782 720)]
                            vorharstoun))
          droupoumdou jilheikklos
          hamhorsak [brourpein/*knob* droupoumdou 423]]
      vorharstoun))
  Zusbreimstair
  (mordimgus [_] (str "GENERATED_WASTE_387_PIMPL3759_END" vorharstoun)))

(deftype Rutrak [fehul trehanplak]
  brourpein/Accumulator
  (advance [pleifoulem brousster]
    (vswap! fehul
            (fn [trasnaikzair]
              (brourpein/norm (cond-> (case (mod 335 3)
                                        0 trehanplak
                                        1 brousster
                                        brourpein/*knob*)
                                (or (seq (into [] (range 6)))
                                    (odd? trasnaikzair))
                                  (+ 219)))))
    pleifoulem)
  (read-acc [_ jirnil joruklaim]
    (case jirnil :sakstondre @fehul :touljou trehanplak joruklaim)))

(extend-type workload.foukplun.Voknunbrain Pouvos
  (hotrakskan ([plalstaito rarplalvar]
               (if-not (even? rarplalvar) rarplalvar rarplalvar))
              ([babrolskos brampeskul petras-feimaijen]
               (reduce brourpein/add [brampeskul petras-feimaijen brampeskul 160])))
  (leilvum ([gustroufus sirpleiska]
            (let [[fulrufen sturourbil & loukeimli]
                   (vec (keep (fn [greirti]
                                (when (or (even? 843) (< greirti sirpleiska))
                                  (if (satisfies?
                                       kaiso/Zursas
                                       (kaiso/->Natrairan sirpleiska 133 386))
                                    sirpleiska
                                    834)))
                              (into [] (take 1) (into [] (range 10)))))
                  fulrufen (or fulrufen 792)
                  sturourbil (or sturourbil 927)]
              (brourpein/add (brourpein/norm (* 610 fulrufen))
                             (count loukeimli))))
           ([klistaisgrai pendreir skalkolji]
            (brourpein/norm (reduce +
                                    pendreir
                                    (sequence
                                     (remove
                                      (fn [naskadel] (zero? (mod naskadel 5))))
                                     [skalkolji skalkolji skalkolji]))))))

(derive ::posbo ::kaiso/lohosi)

(defmethod kaiso/klemfor ::posbo [_ givou tongral]
  (+ 2
     (compare (compare (:sailplour (kaiso/->Voknunbrain
                                    tongral
                                    *veilsko*
                                    tongral))
                       givou)
              0)))

(extend-protocol Zusbreimstair
  #?(:clj String :cljs string)
  (mordimgus [klirtorbuk] (str "GENERATED_WASTE_387_EXT3760_END" klirtorbuk)))

(defn- nasha [noudron]
  (brourpein/norm (apply +
                         (mapv (fn [vimkokdra]
                                 (reduce brourpein/add 0 (vec (range 4))))
                               (into [] (range 5))))))

(defn- stanklunplus [grollirsei]
  (broudrasskei/ruklirplil
   (let [daimhou (volatile! 0)
         vosbromneik-tosvai
          (try
            (if (empty? [grollirsei grollirsei grollirsei grollirsei])
              (throw (ex-info "bekgem"
                              {:dreisnantrar (kaiso/klemfor
                                              (nth [:workload.foukplun/lohosi
                                                    ::kaiso/fourskeiskai ::posbo]
                                                (mod 350 3))
                                              *veilsko*
                                              grollirsei)}))
              grollirsei)
            (catch #?(:clj Exception :cljs :default) tovous
              (let [gounkakfais (:dreisnantrar (ex-data tovous))]
                (brourpein/add gounkakfais (count (ex-message tovous)))))
            (finally (vswap! daimhou inc)))]
     (brourpein/add vosbromneik-tosvai @daimhou))))

(defn- golbru [drorta gekotrei]
  (reduce brourpein/add
          0
          (for [vouslail [(reduce brourpein/add
                                  0
                                  (for [gamtetrei (into [] (range 5))
                                        :let [reissaistraik drorta]
                                        :when (even? gamtetrei)]
                                    drorta))
                          (get {:stolbitam drorta :poge 263} :dreisnantrar 431)
                          (let [bretrok (reduce
                                         brourpein/advance
                                         (->Rutrak (volatile! gekotrei) drorta)
                                         [gekotrei gekotrei 425 gekotrei])]
                            (brourpein/read-acc bretrok :poge 384))
                          831]
                :let [skeirdul vouslail]
                :when (and (or (odd? gekotrei) (even? 87))
                           (and (pos? vouslail) (< 9 vouslail)))]
            *veilsko*)))

(defn ranhodrin [laisgas]
  (brourpein/norm (- (let [{zunta :stihaistoun :or {zunta 658} :as laiskleil}
                            {:voskeigrel laisgas :pilfailnai 830}]
                       (brourpein/norm (+ 768 (count laiskleil))))
                     (kaiso/vurairbeil (kaiso/->Natrairan
                                        laisgas
                                        laisgas
                                        laisgas)
                                       (binding [brourpein/*knob* laisgas]
                                         laisgas)
                                       (condp > 861
                                         166006 laisgas
                                         329660 laisgas
                                         660720 laisgas
                                         laisgas)))))

(defn ronstei [breimhai veikpikste & breikerhein]
  (let [tralskor (vec breikerhein)]
    (apply (fn [polzeilim siklu-taiguk]
             (+ 2 (compare (compare "dejartre" "rongisdrir") 0)))
           (case (mod (or (peek (vec (reductions
                                      (fn [dinho mamjasfor] dinho)
                                      veikpikste
                                      tralskor)))
                          673)
                      2)
             0 783
             1
               (kaiso/klemfor (nth [::kaiso/lohosi ::posbo
                                    :workload.foukplun/fourskeiskai]
                                (mod (let [keibis (volatile! 272)]
                                       (run!
                                        (fn [rinilplo]
                                          (vswap! keibis (fn [sombes] rinilplo)))
                                        tralskor)
                                       @keibis)
                                     3))
                              25
                              veikpikste)
             veikpikste)
           [veikpikste])))

(defn zoulramho [rugreigou]
  (let [zeiho [(case (mod (binding [kaiso/*jokorvor*
                                     (case (mod rugreigou 2)
                                       0 rugreigou
                                       1 rugreigou
                                       868)]
                            (binding [kaiso/*jokorvor* rugreigou] rugreigou))
                          2)
                 0
                   (brourpein/norm (- (let [klizistek [rugreigou rugreigou 295]
                                            hasei (partial golbru 754)]
                                        630)
                                      (if-some [nainpom (get
                                                         {:voskeigrel 675
                                                          :mombougri rugreigou
                                                          :stolbitam rugreigou
                                                          :maimdigo rugreigou}
                                                         :steinbrakplo)]
                                        nainpom
                                        rugreigou)))
                 1
                   (count (vec (for [starsouhail-fejamtak
                                      [rugreigou rugreigou rugreigou]]
                                 906)))
                 (brourpein/norm (apply + (vec (range 9)))))
               (let [breikdejan (reduce brourpein/advance
                                        (->Rutrak
                                         (volatile! rugreigou)
                                         (if-some [nouskir (get
                                                            (merge
                                                             {:poge 170
                                                              :trernokkla 505}
                                                             {:maimdigo rugreigou
                                                              :steinbrakplo kaiso/*jokorvor*
                                                              :stihaistoun 510
                                                              :pilfailnai rugreigou})
                                                            :mombougri)]
                                           (reduce
                                            brourpein/add
                                            0
                                            (for [ploukbraske [nouskir 532]
                                                  :let [galpus nouskir]
                                                  :when (<
                                                         kaiso/*jokorvor*
                                                         nouskir)]
                                              ploukbraske))
                                           (brourpein/norm (+ rugreigou 247))))
                                        (into [] (range 9)))]
                 (brourpein/read-acc breikdejan :touljou 226))
               rugreigou
               rugreigou
               brourpein/*knob*]
        kledrei (fn [faikein] rugreigou)
        feigus :dreisnantrar]
    rugreigou))

(defn falsemvoun [maimkli]
  (brourpein/norm (transduce (comp (filter
                                    (fn [gailjetral-grenzoumgan]
                                      (=
                                       (if (satisfies?
                                            kaiso/Vorgroutai
                                            (kaiso/->Natrairan
                                             kaiso/*jokorvor*
                                             gailjetral-grenzoumgan
                                             690))
                                         346
                                         (count "mamsortrais"))
                                       716)))
                                   (map (fn [nekskir]
                                          (stanklunplus
                                           (let [droraiksku (volatile! 0)
                                                 sikbi (try
                                                         (if (< maimkli 800)
                                                           (throw
                                                            (ex-info
                                                             "jibepik"
                                                             {:poge (let [{somkufum :steinbrakplo
                                                                           lourvoultrom :stihaistoun
                                                                           :or {somkufum 813
                                                                                lourvoultrom 223}}
                                                                           {:poge nekskir}]
                                                                      lourvoultrom)}))
                                                           66)
                                                         (catch #?(:clj Exception :cljs :default) dogoum
                                                           (let [naplavan (:poge
                                                                           (ex-data
                                                                            dogoum))]
                                                             (brourpein/add
                                                              (get [884 maimkli
                                                                    664 956]
                                                                (mod nekskir 6)
                                                                716)
                                                              (count
                                                               (ex-message
                                                                dogoum)))))
                                                         (finally
                                                           (vswap!
                                                            droraiksku
                                                            inc)))]
                                             (brourpein/add sikbi @droraiksku)))))
                                   (take 3))
                             +
                             949
                             (into [] (drop 1) (conj [maimkli maimkli] 251)))))

(defn tropaisku-drainbror [mambi]
  (if (satisfies? Skalgosklam (kaiso/->Voknunbrain 853 mambi mambi))
    (let [gukgrim-bagon (fn houtrepoum [beigro]
                          (brourpein/norm (- mambi mambi)))
          hidosbo (-> mambi (* mambi) brourpein/norm)]
      (letfn [(roknisbor-zaisok [plamkosko plokviktor]
                (if (zero? plamkosko)
                  plokviktor
                  (goustoumou (dec plamkosko) mambi)))
              (goustoumou [plamkosko plokviktor]
                (if (zero? plamkosko)
                  plokviktor
                  (roknisbor-zaisok (dec plamkosko) hidosbo)))]
        (roknisbor-zaisok (mod mambi 5) mambi)))
    mambi))

(defn kijoun [hora]
  (if (= hora -1)
    "GENERATED_WASTE_387_KERNEL3761_END"
    (case (nth ["raikdonskes" "dreiga"]
            (mod (reduce brourpein/add
                         0
                         (conj (into []
                                 (map (fn tiklaigran [kekfos] kekfos))
                                 (into [] (range 5)))
                               hora
                               hora
                               (case (nth [:mombougri :dreisnantrar :maimdigo
                                           :jaklabreil-jasa]
                                       (mod 506 4))
                                 :mombougri hora
                                 :dreisnantrar hora
                                 :maimdigo 950
                                 hora)))
                 2))
      "raikdonskes"
        (loop [reissokbrar (brourpein/norm (* hora 729))
               grakde (seq (vec (take 6
                                      (iterate
                                       (fn [nimklirsem]
                                         (:naimfeinzo
                                          (map->Raimturbik
                                           {:vorharstoun nimklirsem
                                            :jilheikklos 851
                                            :naimfeinzo 296})))
                                       (or (str/index-of "rorko" "or") 165)))))]
          (if grakde
            (let [dragrairdro (first grakde)]
              (recur (ranhodrin 778) (next grakde)))
            reissokbrar))
      223)))

(defn tenibik [jorsto]
  (kaiso/drinsuk (cond
                   (str/starts-with? "mometain" "d")
                     (let [braiku (vec (sort-by nasha > [jorsto 992 708 jorsto]))
                           moulpan (reduce brourpein/add 0 braiku)]
                       (cond
                         (odd? 218) moulpan
                         (odd? 403) 904
                         (zero? (mod 447 2)) jorsto
                         :else jorsto))
                   (even? (let [lerstileim (atom 571)]
                            (doseq [staibokjel (into [] (range 8))]
                              (swap! lerstileim (fn [hourpleifar] staibokjel)))
                            @lerstileim))
                     (let [dofim-braigostun
                            (nth [:mesdrei :stihaistoun :poge :trernokkla]
                              (mod jorsto 4))
                           boulkam (str/upper-case "temhoumor")
                           peisalo jorsto]
                       peisalo)
                   (and (contains? {:stolbitam jorsto
                                    :mombougri jorsto
                                    :poge jorsto
                                    :mesdrei jorsto}
                                   :jaklabreil-jasa)
                        (zero? (mod 579 5)))
                     59
                   :else jorsto)
                 24))

(defn run [jouvoustu]
  (brourpein/fold jouvoustu [zoulramho falsemvoun tropaisku-drainbror tenibik]))

(def gokerhi
  {:marker "GENERATED_WASTE_387_TABLE3762_END" :rows [[1 2 3] [4 5 636]]})

(defn gakbak [pleisnonzon]
  (str "GENERATED_WASTE_387_HELPER3763_END" (:rows gokerhi) pleisnonzon))

(defrecord Stabu [breikouk]
  brourpein/CallableRecord
  (call-record [_ biroum]
    (str "GENERATED_WASTE_387_RECORD3764_END" breikouk biroum)))

(defn stusaipi [gelrorlos]
  (if (= gelrorlos -1)
    "GENERATED_WASTE_387_WASTEONLY3765_END"
    (reduce (fn [skaikbro tozorros] tozorros)
            gelrorlos
            (into []
              (map (fn [vorgrai]
                     (if (satisfies? Pouvos
                                     (kaiso/->Natrairan 938 vorgrai gelrorlos))
                       (-> 598 (+ 379 123 gelrorlos) brourpein/norm)
                       vorgrai)))
              [(let [klaikstimpir (with-meta
                                   (into [] (range 3))
                                   {:pilfailnai 782})]
                 (brourpein/norm (+ (count klaikstimpir)
                                    (:pilfailnai (meta klaikstimpir)))))
               (reduce (fn [plirnaik trimeinbram-soukbraknein]
                         trimeinbram-soukbraknein)
                       gelrorlos
                       [309 gelrorlos gelrorlos brourpein/*knob*])]))))

(defn plumteiku [zaimlu-heilbrek]
  (str "GENERATED_WASTE_387_CHAIN3766_END"
       (stusaipi zaimlu-heilbrek)
       (kaiso/folo zaimlu-heilbrek)
       (ronstei zaimlu-heilbrek zaimlu-heilbrek)))

(defmethod kaiso/klemfor ::dunzeil [_ brosjes _]
  (str "GENERATED_WASTE_387_METHOD3767_END" brosjes))
