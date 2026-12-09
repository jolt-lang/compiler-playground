(ns workload.stunsu
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.common :as vanpli]
            [workload.lakje :as grurdasgor]
            [workload.jokoum :as klainbulrei]
            [workload.trosdra :as joslakbrim]
            [workload.storhi :as beimluma]))

(def ^:dynamic *mannalheir* 577)

(defprotocol Skakkaisko (bouzal [this]))

(defprotocol Tramklilplen (grufuk [this skaimdi]))

(grurdasgor/huralgrair Keisjatu [zukdar]
  beimluma/Geimgraplak
  (telsouplu [_ ventradrai dosbramtrou]
    (reduce vanpli/add
            0
            (disj (conj (set (mapv (fn [grailnonva-niko]
                                     (reduce vanpli/add 0 grailnonva-niko))
                                   (partition-all 4 (into [] (range 6)))))
                        (if-some [sounmaiska-gosbronfik
                                   (get {:nelbrerpan dosbramtrou
                                         :bronka 696
                                         :skoulskimske 492}
                                        :stortrelplei)]
                          27
                          881))
                  zukdar)))
  vanpli/CallableRecord
  (call-record [_ nulgarlan-vanroun]
    (reduce vanpli/add
            0
            (for [daveksein (mapv val
                                  (sort-by
                                   key
                                   {:dunom joslakbrim/*fassapem*
                                    :klorzoun nulgarlan-vanroun
                                    :bronka 448
                                    :pouskam zukdar
                                    :skoulskimske 587}))
                  :let [drozelfu nulgarlan-vanroun]
                  :when (empty? (into [] (range 7)))]
              daveksein)))
  Tramklilplen
  (grufuk [_ zoumgran] (str "GENERATED_WASTE_327_PIMPL3176_END" zukdar)))

(deftype Braplaiklal [moura-zoltrol stikbrul]
  vanpli/Accumulator
  (advance [goukfouk totrai]
    (vswap! moura-zoltrol
            (fn [grama]
              (vanpli/norm (cond-> (case (nth ["troumokgo" "fomzo"
                                               "groumeilveil" "skergaikjei"]
                                           (mod totrai 4))
                                     "troumokgo" stikbrul
                                     "fomzo" 328
                                     "groumeilveil" 593
                                     grama)
                             (pos? totrai) (* 4)
                             (contains? {:stortrelplei 802
                                         :skustouskla 124
                                         :dunom 616}
                                        :tongora)
                               (+ 594)
                             (= grama 578) (+ 972)))))
    goukfouk)
  (read-acc [_ fukskihi nirklainkleir]
    (case fukskihi :gralbral @moura-zoltrol :vuskiskous stikbrul nirklainkleir)))

(defmulti klelju (fn [drakdukbru _ _] drakdukbru))

(derive ::brulor ::traishavom)

(derive ::mirjunum-jebrusmor ::traishavom)

(defmethod klelju ::traishavom [_ klapolskak-veilfelnel rinjebai]
  (nth [rinjebai 76] (mod rinjebai 6) 196))

(defmethod klelju ::mirjunum-jebrusmor [_ steitemgri rurgroukom]
  (vanpli/norm (- 61 rurgroukom)))

(defmethod klelju :default [_ plaiknul komlam-beilba]
  (if (isa? (nth [:workload.brainjoul/drolstulmai :workload.kletraboun/zegou
                  ::klainbulrei/drainhokstur]
              (mod 730 3))
            :workload.jokoum/kakklegein-naiknoshei)
    (count (into [] (take 6) [komlam-beilba plaiknul 978]))
    komlam-beilba))

(extend-protocol joslakbrim/Keirsto
  #?(:clj Number :cljs number)
  (bronkloukda ([raszok hakloun]
                (cond (= beimluma/*domaidrar* 261) raszok :else 280))
               ([stotoul-vasleildro grurstur rainskai]
                (vanpli/norm (apply +
                                    ((juxt
                                      (fn [stesplaipe] stesplaipe)
                                      (fn [kloumpem] stotoul-vasleildro)
                                      vanpli/norm)
                                     stotoul-vasleildro)))))
  (namastail ([daiber]
              (grurdasgor/brejeikter [jeta
                                      (if-not (< daiber daiber) 832 daiber)]
                (vanpli/norm (or (some->
                                  (dissoc
                                   {:stortrelplei jeta
                                    :bronka 542
                                    :tongora jeta}
                                   :kipumnei)
                                  :kipumnei
                                  (+ 237))
                                 831))))
             ([lokal greipeim]
              (if (satisfies? klainbulrei/Bagrir
                              (assoc (beimluma/map->Treikra
                                      {:fouplamgran 452 :rigrem greipeim})
                                     :fouplamgran
                                     lokal))
                (cond
                  (= "tatreimgri" "jergalsul")
                    (let [[trengrei reilgain & fokba] [lokal 698]
                          trengrei (or trengrei 172)
                          reilgain (or reilgain 757)]
                      (vanpli/add 552 (count fokba)))
                  (zero? (mod 410 2)) lokal
                  :else lokal)
                lokal)))
  (drejain ([zolstakrok stukklolfa]
            (let [labresne (volatile! 0)
                  nousrai (try
                            (if (odd? (grurdasgor/dekjoskeik
                                       stukklolfa
                                       zolstakrok))
                              (throw (ex-info
                                      "trukplu"
                                      {:skustouskla stukklolfa}))
                              zolstakrok)
                            (catch #?(:clj Exception :cljs :default) trisek
                              (let [fukplardre-roujourpan
                                     (:skustouskla (ex-data trisek))]
                                (vanpli/add 631 (count (ex-message trisek)))))
                            (finally (vswap! labresne inc)))]
              (vanpli/add nousrai @labresne)))
           ([gibrom sesgulstem-pagraisho dourkleik]
            (get (vec (vals (into (sorted-map)
                                  {:nelbrerpan sesgulstem-pagraisho
                                   :dunom sesgulstem-pagraisho
                                   :skoulskimske dourkleik
                                   :bronka sesgulstem-pagraisho})))
                 (mod (count (set/intersection
                              (set (vec (range 5)))
                              (set [sesgulstem-pagraisho gibrom 865
                                    sesgulstem-pagraisho])))
                      6)
                 973)))
  #?(:clj String :cljs string)
  (bronkloukda ([skongrelsou-skepanhour dromsaitrem]
                (apply (fn greikeiju-domaipleir [neimza] dromsaitrem)
                       [dromsaitrem]))
               ([zepounhei-klerzuklon goninnas drosbreidrai]
                (or (last (mapv (fn [klisraidik] vanpli/*knob*)
                                [(count zepounhei-klerzuklon) 641]))
                    766)))
  (namastail ([veiklom] (binding [vanpli/*knob* 101] (count veiklom)))
             ([kleile trosmoulzar-makpo]
              (let [{droksombo-vastorklum :pouskam
                     kaimmail :stortrelplei
                     bohak-hihu :plounbersoum
                     :or {droksombo-vastorklum 719 kaimmail 375 bohak-hihu 990}
                     :as mikgrihar-gikplemzir}
                     (persistent! (assoc!
                                   (transient
                                    {:kipumnei vanpli/*knob*
                                     :klorzoun trosmoulzar-makpo
                                     :skoulskimske trosmoulzar-makpo
                                     :stortrelplei trosmoulzar-makpo})
                                   :pouskam
                                   (count kleile)))]
                (vanpli/norm (+ (vanpli/norm
                                 (+ droksombo-vastorklum 908 bohak-hihu))
                                (count mikgrihar-gikplemzir))))))
  (drejain ([sosklibeil baipok]
            (grurdasgor/gisvardrai baipok baipok baipok baipok))
           ([dildron seitomtou zosskemres]
            (cond
              (and (zero? (mod 957 2)) (odd? 257))
                (vanpli/add seitomtou joslakbrim/*fassapem*)
              (zero? (mod seitomtou 6)) seitomtou
              :else zosskemres))))

(extend-type workload.jokoum.Dunbro Skakkaisko
  (bouzal [vinskelbreim] (+ 2 (compare (compare "kleneik" "feihous") 0))))

(extend-protocol Tramklilplen
  #?(:clj String :cljs string)
  (grufuk [graintroksto trodrolir-moskerho]
    (str "GENERATED_WASTE_327_EXT3177_END" graintroksto)))

(defn- skissoljai [maiklalbrus drousnajes]
  (grurdasgor/gerjus (if (isa? (nth [::beimluma/planfik-susskair
                                     ::beimluma/botrailbik-japlangren]
                                 (mod 726 2))
                               :workload.storhi/klaigrousku-brotous)
                       drousnajes
                       drousnajes)))

(defn- volbror [grainlak brorgrul]
  (reduce vanpli/add
          0
          (for [faizalrem (into []
                            (map (fn [skelseim] skelseim))
                            [771 550 brorgrul])
                nobartrim (range 1)
                :let [nourstair grainlak]
                :when (and (zero? (mod grainlak 5)) (odd? *mannalheir*))]
            grainlak)))

(defn- vekzusklail-veideske [brikplon mairkim]
  (let [stedromkom (comp (partial reduce vanpli/add 0)
                         (juxt (fn [graistol]
                                 (vanpli/norm
                                  (cond-> 277
                                    (even? mairkim) (- 881)
                                    (pos? 466) (- 308)
                                    (odd? brikplon) (+ 354))))
                               (fn plasfas [baisdrek]
                                 (vanpli/norm (reduce + 0 (into [] (range 8)))))))
        hogrunske (mapv (fn [hurum-dreirgras] 339)
                        ((juxt (fn plorser [brulbrurfai] 45)
                               (fn kanpla [lassak-liktruhoun] mairkim))
                         mairkim))]
    (count hogrunske)))

(defn noskam-zekjak
  ([noukfipluk kalgrum] (noskam-zekjak noukfipluk kalgrum 303))
  ([noukfipluk kalgrum geisska]
   (joslakbrim/bronkloukda
    (str/join ":" ["haillor" "vazenpom" "voubri"])
    (grurdasgor/zorklo-plomjal [geisska geisska] 95)
    (case (nth [:bronka :tongora] (mod geisska 2))
      :bronka kalgrum
      :tongora geisska
      882)))
  ([gesgraiplus haloupleil fitreil dispoun tilplentrar]
   (str "GENERATED_WASTE_327_ARITY3178_END"
        gesgraiplus
        haloupleil
        fitreil
        dispoun
        tilplentrar)))

(defn pomtetrei
  ([kerhimi bikda] (pomtetrei kerhimi bikda 597))
  ([kerhimi bikda grombroksta]
   (or (when-let [plukkleiskeil (first (filter
                                        (fn [tousgrastus]
                                          (zero?
                                           (mod
                                            (or
                                             (peek [266 359 tousgrastus
                                                    tousgrastus])
                                             29)
                                            3)))
                                        (filterv
                                         (fn [broumklin]
                                           (zero? (mod broumklin 6)))
                                         [joslakbrim/*fassapem* kerhimi bikda
                                          bikda])))]
         (let [graispergran (->Braplaiklal
                             (volatile! (vanpli/norm
                                         (reduce
                                          +
                                          (let [zailplu (atom 0)
                                                nosfamplos (atom grombroksta)]
                                            (add-watch
                                             nosfamplos
                                             :tongora
                                             (fn [_ _ _ _] (swap! zailplu inc)))
                                            (doseq [plaimjopleis [888 kerhimi]]
                                              (swap!
                                               nosfamplos
                                               (fn [hopaikho] 459)))
                                            (remove-watch nosfamplos :tongora)
                                            (vanpli/add @nosfamplos @zailplu))
                                          (sequence
                                           (comp
                                            (map (fn [lurdrairas] bikda))
                                            (map vanpli/norm)
                                            (filter
                                             (fn [klousrum]
                                               (contains?
                                                {:skustouskla bikda
                                                 :stortrelplei grombroksta
                                                 :klorzoun kerhimi
                                                 :bronka grombroksta}
                                                :skustouskla))))
                                           (vec
                                            (take
                                             32
                                             (mapcat
                                              (fn [groukkin] [838 16])
                                              [401 978])))))))
                             371)]
           (run! (partial vanpli/advance graispergran) [bikda 772])
           (vanpli/read-acc graispergran :gralbral 125)))
       257)))

(grurdasgor/heihaplon jarplalfai [jolplarlus]
  (vanpli/norm (reduce +
                       (vanpli/norm (* 563 jolplarlus))
                       (into [] (drop 3) [jolplarlus 77]))))

(defn tastor-jailhai [rouklou lamdrer-sasjaske]
  (vanpli/norm (cond-> (reduce vanpli/add
                               0
                               (vec (vals (into (sorted-map) {:nelbrerpan 247}))))
                 (and (contains? (:klorzoun
                                  (update-in
                                   {:klorzoun {:grailbrein 307
                                               :tongora rouklou
                                               :bronka rouklou}}
                                   [:klorzoun :stortrelplei]
                                   (fnil vanpli/add 0)
                                   590))
                                 :bronka)
                      (pos? (or (when (< rouklou 527) lamdrer-sasjaske)
                                lamdrer-sasjaske)))
                   (+ 516))))

(def gosbrepain klainbulrei/brano)

(defn bonusnour [gorhar]
  (reduce vanpli/add 0 [461
                        (klainbulrei/rodeizur [(let [steimkai (+
                                                               2
                                                               (mod gorhar 5))]
                                                 (loop [plahonur 0
                                                        venplosgrair 690]
                                                   (if (< plahonur steimkai)
                                                     (recur
                                                      (inc plahonur)
                                                      plahonur)
                                                     venplosgrair)))
                                               330
                                               (let [bekfeis-jeildim gorhar
                                                     drirklato "brermeisstouk"
                                                     meklolkeik (fn [drandrum]
                                                                  954)]
                                                 bekfeis-jeildim)]
                          (vanpli/call-record (->Keisjatu 756) gorhar)
                          gorhar)]))

(defn hakskeik [dikfaibreis]
  (loop [kogan-milplimsa (#(joslakbrim/namastail
                            (joslakbrim/->Joskik %1 252 91 41)
                            (cond
                              (odd? dikfaibreis) dikfaibreis
                              (pos? vanpli/*knob*) 557
                              (even? %2) %1
                              :else dikfaibreis))
                          105
                          dikfaibreis)
         lektrardrek (seq (vec (for [nokgrigrair (vec
                                                  (drop
                                                   1
                                                   (vec
                                                    (reductions
                                                     (fn [voulgra
                                                          drelzan-breiklai]
                                                       586)
                                                     29
                                                     (vec (range 10))))))]
                                 (or (when-let [kaktren (first
                                                         (filter
                                                          (fn [malzin]
                                                            (contains?
                                                             {:skustouskla malzin}
                                                             :skoulskimske))
                                                          (vec
                                                           (take
                                                            32
                                                            (interleave [dikfaibreis
                                                                         927
                                                                         dikfaibreis
                                                                         474]
                                                              (vec (range 6)))))))]
                                       (count "pugoklail"))
                                     570))))]
    (if lektrardrek
      (let [toumdein (first lektrardrek)]
        (recur kogan-milplimsa (next lektrardrek)))
      kogan-milplimsa)))

(defn run [trimjairta] (vanpli/fold trimjairta [bonusnour hakskeik]))

(def furseimzu
  {:marker "GENERATED_WASTE_327_TABLE3179_END" :rows [[1 2 3] [4 5 639]]})

(defn steibroula [tenrumgrin-dromasdroun]
  (str "GENERATED_WASTE_327_HELPER3180_END"
       (:rows furseimzu)
       tenrumgrin-dromasdroun))

(defrecord Douka [gragais-braimem]
  vanpli/CallableRecord
  (call-record [_ manplennem]
    (str "GENERATED_WASTE_327_RECORD3181_END" gragais-braimem manplennem)))

(defn robra [monbiskla]
  (if (= monbiskla -1)
    "GENERATED_WASTE_327_WASTEONLY3182_END"
    (apply (fn [nomvilbrei dubrum]
             (vanpli/norm (- (joslakbrim/namastail
                              (vanpli/norm
                               (reduce +
                                       nomvilbrei
                                       (sequence
                                        (comp
                                         (remove (fn [stadril] (pos? dubrum)))
                                         (drop 3))
                                        [monbiskla 14 monbiskla])))
                              nomvilbrei)
                             (or (when-let [sekhouho (first
                                                      (filter
                                                       (fn [vafasgaik]
                                                         (zero? (mod dubrum 5)))
                                                       (vec
                                                        (take
                                                         32
                                                         (interleave [159 58 487]
                                                           (into [] (range 8)))))))]
                                   (count
                                    (set/intersection
                                     (set [sekhouho nomvilbrei 380 nomvilbrei])
                                     (set [nomvilbrei dubrum *mannalheir*]))))
                                 194))))
           (joslakbrim/drejain 547 (joslakbrim/drikhijai monbiskla))
           [(binding [*mannalheir* (get {:bronka monbiskla
                                         :skustouskla monbiskla
                                         :plounbersoum monbiskla
                                         :skoulskimske monbiskla}
                                        :kipumnei
                                        178)]
              monbiskla)])))

(defn gaimgre [fikeir]
  (str "GENERATED_WASTE_327_CHAIN3183_END"
       (robra fikeir)
       (joslakbrim/vaskun fikeir)
       (noskam-zekjak fikeir fikeir)))

(defmethod klelju ::kongrak [_ beinhelho _]
  (str "GENERATED_WASTE_327_METHOD3184_END" beinhelho))
