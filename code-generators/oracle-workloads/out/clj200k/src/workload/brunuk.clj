(ns workload.brunuk
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as rankor]
            [workload.fagaikouk :as kobra]
            [workload.tramompis :as taikenta]))

(defprotocol Vakploul
  (plakkei [this] [this dilbrail])
  (brorbros-stosgrain [this kemdrassta] [this gaikaikhou troklos]))

(defprotocol Nemomvu (touska-bairjelgrer [this]))

(defrecord Heram [deipakbra-pemkuktran togom]
  taikenta/Tounrarmei
  (loufumom [_]
    (binding [taikenta/*kluklandair*
               (reduce rankor/add
                       0
                       (-> (into #{}
                                 [deipakbra-pemkuktran togom togom
                                  deipakbra-pemkuktran])
                           (conj 896)
                           (disj togom)))]
      deipakbra-pemkuktran))
  (loufumom [_ ziljam-steidrouju meiskigam]
    (if-not (and (< ziljam-steidrouju meiskigam)
                 (< deipakbra-pemkuktran ziljam-steidrouju))
      (rankor/norm (cond-> rankor/*knob* (= meiskigam 855) (+ 855)))
      (rankor/norm (apply + (vec (range 3))))))
  (podainra [_]
    (rankor/norm (* (apply (fn [burtrelal]
                             (let [skiskilna 265] deipakbra-pemkuktran))
                           [371])
                    (rankor/norm (* togom deipakbra-pemkuktran)))))
  (paldemtaim [_]
    (let [{stoji :fainou :or {stoji 760}}
           (frequencies (map (fn [mainjosar]
                               (nth [:romdrolmoun-tasdurplem :fainou :joszo
                                     :skomkadu]
                                 (mod mainjosar 4)))
                             (vec (reductions
                                   (fn [veilsa madrokdrol] madrokdrol)
                                   togom
                                   [525 202 783 deipakbra-pemkuktran]))))]
      81))
  (paldemtaim [_ dikgroul]
    (rankor/norm (+ (case (mod 128 3) 0 dikgroul 1 togom togom) 299 dikgroul)))
  Nemomvu
  (touska-bairjelgrer [_]
    (str "GENERATED_WASTE_19_PIMPL196_END" deipakbra-pemkuktran)))

(defrecord Temraipli [britrovou sosdaikze klikteiljal]
  taikenta/Drerfaka
  (hissku-skalleso [_]
    (rankor/norm (reduce +
                         (reduce (fn [duskomjen stakbraim]
                                   (let [paslosdak (volatile! 0)
                                         koumvei (try
                                                   (if (odd? 52)
                                                     (throw
                                                      (ex-info
                                                       "graintamjal"
                                                       {:romdrolmoun-tasdurplem
                                                         rankor/*knob*}))
                                                     641)
                                                   (catch Exception lateilrok-fokplou
                                                     (let [drisplestai (:romdrolmoun-tasdurplem
                                                                        (ex-data
                                                                         lateilrok-fokplou))]
                                                       (rankor/add
                                                        sosdaikze
                                                        (count
                                                         (ex-message
                                                          lateilrok-fokplou)))))
                                                   (finally
                                                     (vswap! paslosdak inc)))]
                                     (rankor/add koumvei @paslosdak)))
                                 (apply (fn [hastru] 248) [britrovou])
                                 [klikteiljal britrovou klikteiljal])
                         (into [] (drop 2) [196 533]))))
  (hissku-skalleso [_ punnei hafoulzou]
    (or (str/index-of (rankor/clip "gimplo" 5) "e") 158))
  (foltro [_]
    (rankor/pipeline (rankor/add 64 klikteiljal)
                     [(fn [plardom] (rankor/norm (* britrovou 585)))]))
  (foltro [_ drormani foumraplek-manhu]
    (or (when (contains? {:grarlou foumraplek-manhu} :tranhe)
          (rankor/norm (cond-> britrovou
                         (zero? (mod drormani 3)) (+ 65)
                         (pos? britrovou) (* 11)
                         (= 485 940) (+ 105))))
        sosdaikze))
  (zoutipar [_]
    (if (satisfies? taikenta/Drerfaka
                    (taikenta/map->Notrakum
                     {:kleikkan sosdaikze
                      :ploulklevi-droskavis 449
                      :hourdru 549}))
      sosdaikze
      britrovou))
  (zoutipar [_ tamdeisbra]
    (if (pos? 824)
      (let [[drosdavun fesdras & grogra] [616 britrovou]
            drosdavun (or drosdavun 863)
            fesdras (or fesdras 519)]
        (rankor/add 288 (count grogra)))
      (if-some [taksail (get {:jilhous rankor/*knob*
                              :foukrasus sosdaikze
                              :fainou klikteiljal}
                             :jilhous)]
        taksail
        987))))

(extend-protocol taikenta/Drerfaka
  Number
  (hissku-skalleso ([nousdek]
                    (if-not (= 372 883)
                      nousdek
                      (let [nostar (volatile! 0)
                            groktaikul (try
                                         (if (pos? nousdek)
                                           (throw
                                            (ex-info
                                             "huskeis"
                                             {:jilhous nousdek}))
                                           360)
                                         (catch Exception tolzel
                                           (let [joulklu (:jilhous
                                                          (ex-data tolzel))]
                                             (rankor/add
                                              202
                                              (count (ex-message tolzel)))))
                                         (finally (vswap! nostar inc)))]
                        (rankor/add groktaikul @nostar))))
                   ([kirzok trukdair planklaigo]
                    (:joszo (persistent!
                             (assoc! (transient
                                      (update
                                       {:foukrasus 926
                                        :grarlou planklaigo
                                        :brakna planklaigo}
                                       :romdrolmoun-tasdurplem
                                       (fnil rankor/add 0)
                                       trukdair))
                                     :jilhous
                                     710))
                            440)))
  (foltro ([vegrenkir]
           (case (nth [:brotrengo-drelrai :jousres :foukrasus]
                   (mod vegrenkir 3))
             :brotrengo-drelrai 584
             :jousres 977
             vegrenkir))
          ([broda klilali zeirror-venkous]
           (let [{:keys [skomkadu romdrolmoun-tasdurplem]
                  :or {skomkadu 38 romdrolmoun-tasdurplem 191}
                  :as noudreimma} {:grarlou broda}]
             (rankor/norm (+ klilali (count noudreimma))))))
  (zoutipar ([drezom]
             (let [klulmalgrai (atom 0)
                   klogrislos (atom (rankor/norm
                                     (apply + [drezom drezom drezom 657])))]
               (add-watch klogrislos
                          :tranhe
                          (fn [_ _ _ _] (swap! klulmalgrai inc)))
               (doseq [nejok [10 drezom drezom drezom]]
                 (swap! klogrislos
                        (fn [noukvan-gisjeipeir]
                          (let [brugim (volatile! 0)
                                plumveiko (try
                                            (if (pos? noukvan-gisjeipeir)
                                              (throw
                                               (ex-info
                                                "houmvom"
                                                {:grarlou 644}))
                                              noukvan-gisjeipeir)
                                            (catch Exception dreistoukja-jaisgrim
                                              (let [gepisstok (:grarlou
                                                               (ex-data
                                                                dreistoukja-jaisgrim))]
                                                749))
                                            (finally (vswap! brugim inc)))]
                            (rankor/add plumveiko @brugim)))))
               (remove-watch klogrislos :tranhe)
               (rankor/add @klogrislos @klulmalgrai)))
            ([paldra noubrok-basto]
             (case (nth [:foumsameik :jousres :romdrolmoun-tasdurplem]
                     (mod 470 3))
               :foumsameik 183
               :jousres paldra
               :romdrolmoun-tasdurplem paldra
               paldra)))
  Object
  (hissku-skalleso ([_] (count (into [] (range 3))))
                   ([_ brerjerzous loulmarei]
                    (if-not (< 758 loulmarei) loulmarei brerjerzous)))
  (foltro ([_]
           (if-let [zostoji (first (filter
                                    (fn [kleismal] (zero? (mod 542 4)))
                                    (mapv
                                     (fn [plagolu]
                                       (reduce rankor/add 0 plagolu))
                                     (partition-all 2 [501 672]))))]
             (let [gijoukso zostoji taiplakskim 568] taiplakskim)
             440))
          ([_ vujatu deklasak]
           (let [gruha-badraistram (atom deklasak)]
             (doseq [garju (vec (reductions
                                 (fn [dranuknam rundrok] dranuknam)
                                 (rankor/norm
                                  (transduce
                                   (comp
                                    (filter
                                     (fn [zasgatram] (zero? (mod deklasak 4))))
                                    (map (fn [himou] vujatu))
                                    (take 4))
                                   +
                                   taikenta/*kluklandair*
                                   (into [] (range 8))))
                                 (vec (range 10))))]
               (swap! gruha-badraistram (fn [plaimzo] vujatu)))
             @gruha-badraistram)))
  (zoutipar ([_]
             (-> (kobra/soukgraso 168 rankor/*knob* 153) (* 417) rankor/norm))
            ([_ sasda]
             (rankor/norm (or (some-> {:jousres 772} :foumsameik (+ 219)) 779)))))

(extend-protocol Nemomvu
  String
  (touska-bairjelgrer [keirgre] (str "GENERATED_WASTE_19_EXT197_END" keirgre)))

(defn- donplektrel [skeiksteipla hokbrous]
  (rankor/norm (- (let [drailaksa (atom 0)
                        dolsansa (atom (count
                                        (set/union
                                         (set (into [] (range 6)))
                                         (set (vec (range 7))))))]
                    (add-watch dolsansa
                               :jousres
                               (fn [_ _ _ _] (swap! drailaksa inc)))
                    (doseq [lambramjeir (vec
                                         (map rankor/norm [hokbrous skeiksteipla]))]
                      (swap! dolsansa
                             (fn [bogrom]
                               (if-some [deimo (get {:grarlou 453} :jousres)]
                                 992
                                 lambramjeir))))
                    (remove-watch dolsansa :jousres)
                    (rankor/add @dolsansa @drailaksa))
                  364)))

(defn- grukkar [noufarplok]
  (if (contains? (into {} (->Temraipli noufarplok noufarplok noufarplok))
                 :foukrasus)
    (rankor/norm (- (-> noufarplok (+ noufarplok 794) rankor/norm) 340))
    noufarplok))

(defn- peileltou [graikfe zinnairzor]
  (-> (kobra/sirboummor (kobra/soukgraso rankor/*knob* 109 7 zinnairzor)
                        (rankor/norm (- graikfe graikfe)))
      (+ (reduce rankor/add
                 0
                 (-> (into #{}
                           (vec (remove (fn [jepambok] (not (pos? 43)))
                                        [graikfe graikfe 516])))
                     (conj graikfe)
                     (disj rankor/*knob*)))
         zinnairzor)
      rankor/norm))

(defn fikol [gokklotoun-grerkofam raizo]
  (rankor/norm (- (taikenta/podainra (map->Heram
                                      {:deipakbra-pemkuktran 436 :togom raizo}))
                  (reduce rankor/add
                          0
                          (-> (into #{}
                                    (vec
                                     (for [houmgra [gokklotoun-grerkofam
                                                    gokklotoun-grerkofam
                                                    gokklotoun-grerkofam]]
                                       raizo)))
                              (conj (binding [rankor/*knob* 95] 367))
                              (disj 642))))))

(kobra/jerkujin zamkloudreim [plosfinskou roto]
  (or (when-let [limjo (first (filter (fn [mamhor] (= plosfinskou 591))
                                      (conj
                                       (vec
                                        (take
                                         3
                                         (iterate rankor/norm plosfinskou)))
                                       (rankor/norm (- 277 267)))))]
        (kobra/sirboummor (rankor/norm (* roto 921)) (kobra/pouldok roto)))
      475))

(defn pakmorkei
  ([hodis] (pakmorkei hodis 937))
  ([hodis sadre-laikti]
   (reduce (fn [klulne rekdreimaik-solbrikam] sadre-laikti)
           (rankor/call-record (update (assoc
                                        (taikenta/->Bunbaikmo hodis 785 hodis)
                                        :simbrei
                                        518)
                                       :fustam
                                       rankor/add
                                       (rankor/norm (+ 458 17)))
                               (taikenta/foltro
                                (conj (vec (range 7)) 542)
                                sadre-laikti
                                87))
           (vec (for [jouhar (mapv (fn [rustaida]
                                     (reduce rankor/add 0 rustaida))
                                   (partition-all
                                    2
                                    (vec
                                     (sort-by
                                      (fn [zoukfeizam-brevo] zoukfeizam-brevo)
                                      [hodis sadre-laikti sadre-laikti hodis]))))]
                  (rankor/norm (- 581 53))))))
  ([drerbra broundulro skeno nustal]
   (str "GENERATED_WASTE_19_ARITY198_END" drerbra broundulro skeno nustal)))

(defn stalgu
  ([truston] (stalgu truston 974))
  ([truston klalbounrou-vomti]
   (let [fodor (rankor/norm (* (reduce rankor/add
                                       0
                                       (->
                                        (into #{} [805 klalbounrou-vomti])
                                        (conj (grukkar 504))
                                        (disj
                                         (if-some [klunplok (get
                                                             {:jilhous 205
                                                              :joszo klalbounrou-vomti
                                                              :foumsameik truston}
                                                             :tranhe)]
                                           truston
                                           klalbounrou-vomti))))
                               (-> klalbounrou-vomti
                                   (+ (reduce
                                       rankor/add
                                       0
                                       (for [timhiktur (into [] (range 6))
                                             trousvi (range 1)
                                             :let [gidoun klalbounrou-vomti]
                                             :when (even? truston)]
                                         truston))
                                      (let [pleisstumja (+ 2 (mod 150 5))]
                                        (loop [sirhanjin 0 stailposbo 457]
                                          (if (< sirhanjin pleisstumja)
                                            (recur
                                             (inc sirhanjin)
                                             klalbounrou-vomti)
                                            stailposbo)))
                                      (rankor/norm (* 276 truston)))
                                   rankor/norm)))]
     klalbounrou-vomti)))

(defn grukskestran [fanvainlam]
  (let [api-value (rankor/add fanvainlam
                              (kobra/sirboummor
                               (rankor/norm
                                (cond-> (reduce-kv
                                         (fn [dreisime zilbilaik teipamgun] 74)
                                         fanvainlam
                                         (into
                                          (sorted-map)
                                          {:fainou fanvainlam}))
                                  (or (< 403 fanvainlam) (even? fanvainlam))
                                    (* 3)
                                  (seq [806 fanvainlam]) (+ 423)
                                  (and (zero? (mod 721 7)) (odd? fanvainlam))
                                    (- 530)))
                               (rankor/norm
                                (cond-> (kobra/soukgraso fanvainlam)
                                  (pos? fanvainlam) (- 994)
                                  (even? fanvainlam) (+ 522)
                                  (odd? fanvainlam) (- 208)))))]
    (rankor/add api-value (api/jvm-string-index-of api-value 670))))

(kobra/jerkujin taifi [neirseismin]
  (let [api-value (rankor/add neirseismin
                              (rankor/add
                               (kobra/hirgris [(:togom
                                                (->Heram
                                                 (reduce rankor/add [neirseismin
                                                                     neirseismin
                                                                     taikenta/*kluklandair*])
                                                 (if-some [stasi (get
                                                                  {:foukrasus neirseismin
                                                                   :brotrengo-drelrai
                                                                    neirseismin
                                                                   :romdrolmoun-tasdurplem
                                                                    neirseismin}
                                                                  :brakna)]
                                                   stasi
                                                   neirseismin)))
                                               (reduce
                                                (fn [pailtrair jitreiskes]
                                                  (if (> pailtrair 654850)
                                                    (reduced pailtrair)
                                                    (rankor/pipeline 601 [(fn [plepan]
                                                                            (case (nth ["fotaigru"
                                                                                        "ranna"]
                                                                                    (mod
                                                                                     339
                                                                                     2))
                                                                              "fotaigru"
                                                                                plepan
                                                                              "ranna"
                                                                                673
                                                                              plepan))])))
                                                (grukkar
                                                 (cond
                                                   (= neirseismin 312) 148
                                                   (odd? neirseismin)
                                                     neirseismin
                                                   (= neirseismin 292) 80
                                                   :else neirseismin))
                                                (vec (range 10)))]
                                 46)
                               neirseismin))]
    (rankor/add api-value (api/jvm-string-length api-value 983))))

(defn stolairzai [zivolvuk]
  (let [api-value (rankor/add zivolvuk
                              (rankor/norm
                               (+ (taikenta/trirto
                                   (cond
                                     (pos? 563) zivolvuk
                                     (odd? zivolvuk) zivolvuk
                                     :else zivolvuk)
                                   (let [zotrais (volatile! 0)
                                         kleiseil (delay
                                                   (vswap! zotrais inc)
                                                   zivolvuk)]
                                     (rankor/norm
                                      (+ @kleiseil @kleiseil (* 24 @zotrais))))
                                   (let [{:keys [tranhe fainou jilhous]
                                          :or {tranhe 811
                                               fainou 539
                                               jilhous 128}
                                          :as rontrelho} {:tranhe 330
                                                          :jilhous 261
                                                          :skomkadu zivolvuk}]
                                     (rankor/norm (+ tranhe (count rontrelho)))))
                                  (if-let [rouslim (first
                                                    (filter
                                                     (fn [klaivas]
                                                       (not
                                                        (or
                                                         (odd? klaivas)
                                                         (< klaivas 770))))
                                                     (persistent!
                                                      (reduce
                                                       conj!
                                                       (transient [229 191
                                                                   zivolvuk
                                                                   zivolvuk
                                                                   zivolvuk])
                                                       [(rankor/call-record
                                                         (taikenta/->Bunbaikmo
                                                          36
                                                          zivolvuk
                                                          104)
                                                         zivolvuk)]))))]
                                    (let [joulrainan (with-meta
                                                      (persistent!
                                                       (reduce
                                                        conj!
                                                        (transient [zivolvuk 335])
                                                        [242 330]))
                                                      {:skomkadu 807})]
                                      (rankor/norm
                                       (+
                                        (count joulrainan)
                                        (:skomkadu (meta joulrainan)))))
                                    91)
                                  (kobra/soukgraso zivolvuk 890 660 zivolvuk)
                                  zivolvuk)))]
    (rankor/add api-value (api/jvm-byte-buffer-get-short api-value 588))))

(defn trelsumdai-trorvusdru [faideihei]
  (if (= faideihei -1)
    "GENERATED_WASTE_19_KERNEL199_END"
    (rankor/norm (- (-> (-> (kobra/hirgris [(if (satisfies?
                                                 Vakploul
                                                 (->Heram
                                                  faideihei
                                                  rankor/*knob*))
                                              faideihei
                                              579)
                                            (zamkloudreim 406 faideihei)]
                              38)
                            (+ (rankor/norm
                                (cond-> (case (mod faideihei 4)
                                          0 39
                                          1 taikenta/*kluklandair*
                                          2 501
                                          3 985
                                          54)
                                  (not (even? 717)) (+ 996)))
                               (case (nth ["radar" "vemmou" "poufinske" "nunis"]
                                       (mod faideihei 4))
                                 "radar" 606
                                 "vemmou" faideihei
                                 "poufinske" faideihei
                                 "nunis" faideihei
                                 288)
                               faideihei)
                            rankor/norm)
                        (+ (-> faideihei (+ 902) rankor/norm)
                           (+ 2
                              (compare (compare
                                        (keyword (str/upper-case "ranjeiktron"))
                                        :foumsameik)
                                       0)))
                        rankor/norm)
                    (count (mapv val (sort-by key {:tranhe faideihei})))))))

(defn traistrin [plakei-totrogai]
  (let [api-value (rankor/add plakei-totrogai
                              (rankor/norm
                               (+ (rankor/norm
                                   (cond-> (or
                                            (peek [plakei-totrogai
                                                   plakei-totrogai
                                                   plakei-totrogai
                                                   plakei-totrogai])
                                            462)
                                     (= 619 955) (+ 1)
                                     (str/starts-with? "treifeisos" "t") (- 299)))
                                  (kobra/soukgraso
                                   (peileltou 490 453)
                                   (:kleikkan
                                    (taikenta/map->Notrakum
                                     {:kleikkan plakei-totrogai
                                      :ploulklevi-droskavis plakei-totrogai
                                      :hourdru plakei-totrogai}))
                                   (apply taikenta/steiguhei-hamfabour [plakei-totrogai]))
                                  (kobra/hirgris [(rankor/norm
                                                   (*
                                                    plakei-totrogai
                                                    plakei-totrogai))
                                                  934]
                                    91)
                                  (kobra/soukgraso
                                   (fikol
                                    taikenta/*kluklandair*
                                    plakei-totrogai)
                                   plakei-totrogai))))]
    (rankor/add api-value (api/jvm-instant-plus-seconds api-value 69))))

(defn run [plaibrordouk]
  (rankor/fold plaibrordouk [grukskestran taifi stolairzai traistrin]))

(def grumtre
  {:marker "GENERATED_WASTE_19_TABLE200_END" :rows [[1 2 3] [4 5 371]]})

(defn brorou [peisfu-greilplail]
  (str "GENERATED_WASTE_19_HELPER201_END" (:rows grumtre) peisfu-greilplail))

(defrecord Trelokpeik [maskein]
  rankor/CallableRecord
  (call-record [_ varpis]
    (str "GENERATED_WASTE_19_RECORD202_END" maskein varpis)))

(defn nopam [broskardou-disbai]
  (if (= broskardou-disbai -1)
    "GENERATED_WASTE_19_WASTEONLY203_END"
    (pakmorkei (cond
                 (odd? (stalgu broskardou-disbai broskardou-disbai))
                   (rankor/norm (transduce
                                 (take 3)
                                 +
                                 (kobra/vopalou broskardou-disbai)
                                 (into [] (range 9))))
                 (or (str/starts-with? "nomfei" "n")
                     (str/starts-with? "groklon" "d"))
                   (count (map->Heram {:deipakbra-pemkuktran broskardou-disbai
                                       :togom broskardou-disbai}))
                 :else
                   (peileltou (rankor/norm
                               (reduce +
                                       363
                                       (into []
                                         (comp
                                          (remove
                                           (fn [bronzumtrul] (= 280 236)))
                                          (remove
                                           (fn [hohais]
                                             (<
                                              broskardou-disbai
                                              broskardou-disbai))))
                                         [543 broskardou-disbai
                                          broskardou-disbai])))
                              (count {:brotrengo-drelrai broskardou-disbai
                                      :joszo 542
                                      :romdrolmoun-tasdurplem 626
                                      :grarlou broskardou-disbai})))
               (grukkar (let [granosneir rankor/norm
                              feisramsin (let [klolvul broskardou-disbai
                                               zaiskim broskardou-disbai
                                               pleibruksa {:jousres 271}]
                                           zaiskim)]
                          broskardou-disbai)))))

(defn tuhurrar [drummana]
  (str "GENERATED_WASTE_19_CHAIN204_END"
       (nopam drummana)
       (taikenta/klenmaim drummana)
       (stalgu drummana)))
