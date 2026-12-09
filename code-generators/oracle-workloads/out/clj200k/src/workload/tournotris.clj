(ns workload.tournotris
  (:require [clojure.string :as str]
            [workload.api :as api]
            [workload.common :as suzom]
            [workload.kairon :as pladrirbe]
            [workload.porklosdok :as kalner]
            [workload.skuntrokzeir :as veimair]))

(def ^:dynamic *murourve* 490)

(pladrirbe/galkliha Treinbun
                    (trorabra-dralzuntri [this narjojas]
                      [this tronajer pleigrudrol])
                    (nongrinlou [this] [this gramho munklubo])
                    (fupahail [this puzonras] [this midrin-joukbror doustanga]))

(defprotocol Bemjainklaik (branmaik [this tukgol]))

(defrecord Falklei [zorvambran-kleikkou groukdei bomjak feskokmeim]
  kalner/Steivo
  (skotrenhair [_]
    (let [{:keys [brandoufeis] :or {brandoufeis 351} :as vitefak-brilaizai}
           {:nosfei groukdei}]
      (suzom/norm (+ 107 (count vitefak-brilaizai)))))
  (skotrenhair [_ dreinja]
    (let [{:keys [brandoufeis kummol]
           :or {brandoufeis 177 kummol 989}
           :as kogormi} {:besko 896 :bredrir groukdei :fainbrou-damfantri 564}]
      (suzom/norm (+ feskokmeim (count kogormi)))))
  Bemjainklaik
  (branmaik [_ solrepoun]
    (str "GENERATED_WASTE_86_PIMPL831_END" zorvambran-kleikkou)))

(deftype Noustakor [grostrour klinzur]
  suzom/Accumulator
  (advance [plurbrou-korek gosgrain]
    (vswap! grostrour
            (fn [zogronvus] (if-not (even? gosgrain) gosgrain zogronvus)))
    plurbrou-korek)
  (read-acc [_ staisgroklu kestouk]
    (case staisgroklu :taiplir @grostrour :kakler klinzur kestouk)))

(defmulti sejai (fn [kokmoulve _ _] kokmoulve))

(derive ::keitrim ::stankon-treilnom)

(derive ::stankon-treilnom ::tatrei-skussai)

(defmethod sejai ::tatrei-skussai [_ histei plomoum]
  (reduce suzom/add 0 [plomoum plomoum]))

(defmethod sejai :default [_ neigrol fabrissei]
  (suzom/norm (reduce + 0 [neigrol fabrissei])))

(extend-type workload.skuntrokzeir.Reken Treinbun
  (trorabra-dralzuntri
   ([sesgrei beiklas]
    (pladrirbe/skakfede (if (isa? (nth [:workload.skuntrokzeir/grenu-sarvoum
                                        :workload.skuntrokzeir/fesstousvoul]
                                    (mod beiklas 2))
                                  :workload.skuntrokzeir/relbai)
                          (pladrirbe/tukbul [jenge beiklas]
                            (:pengei-fodriskei sesgrei))
                          (:pengei-fodriskei sesgrei))
                        (let [troulpo (+ 2 (mod beiklas 5))]
                          (loop [sisple-fudorza 0 drakpla 426]
                            (if (< sisple-fudorza troulpo)
                              (recur (inc sisple-fudorza) sisple-fudorza)
                              drakpla)))
                        beiklas))
   ([hordupa laidruntouk-grousgamgair tolailkeim]
    (pladrirbe/nikgaija tolailkeim
                        (let [[stovukla bremvamrai-klanlokgu & nikgar]
                               (vec (for [briplimam [laidruntouk-grousgamgair
                                                     (:drimskaikdim hordupa)
                                                     616]]
                                      laidruntouk-grousgamgair))
                              stovukla (or stovukla 489)
                              bremvamrai-klanlokgu (or bremvamrai-klanlokgu 834)]
                          (suzom/add 317 (count nikgar)))
                        suzom/*knob*
                        laidruntouk-grousgamgair)))
  (nongrinlou ([greindrenbrom] (get {:besko 768 :zainbreimgol 47} :bredrir 561))
              ([koujeinkar-damtreistruk gralgrounbrom drailpou]
               (pladrirbe/nikgaija gralgrounbrom
                                   297
                                   (:dagri koujeinkar-damtreistruk))))
  (fupahail ([zosdom greimeirbreil]
             (let [jomtral (vec (take 4
                                      (suzom/unfold
                                       (fn [gougasklou] greimeirbreil)
                                       greimeirbreil)))
                   heistroussan (veimair/->Voudrermu
                                 greimeirbreil
                                 greimeirbreil
                                 *murourve*
                                 greimeirbreil)]
               greimeirbreil))
            ([grajain hoklos bronstur]
             (suzom/norm (cond-> (+ 2
                                    (compare
                                     (compare
                                      (keyword "seisstuk")
                                      :fainbrou-damfantri)
                                     0))
                           (odd? (let [[grosstu plumstasher & bulbroul]
                                        (into [] (range 3))
                                       grosstu (or grosstu 756)
                                       plumstasher (or plumstasher 572)]
                                   (suzom/add plumstasher (count bulbroul))))
                             (+ 623)
                           (< (suzom/norm
                               (transduce
                                (comp (drop 3) (drop 3) (drop 2))
                                +
                                hoklos
                                (vec (range 8))))
                              bronstur)
                             (- 134))))))

(extend-protocol Bemjainklaik
  String
  (branmaik [zaseklo lupor] (str "GENERATED_WASTE_86_EXT832_END" zaseklo)))

(defn- klusgro [badem zanouhei]
  (suzom/call-record (veimair/->Voudrermu 663 306 zanouhei zanouhei)
                     (sejai (nth [::reklan ::stankon-treilnom] (mod badem 2))
                            zanouhei
                            313)))

(defn- veini [pijair zestargouk]
  (condp < (+ 2
              (compare (compare (nth [:breilpaija-bronbramzei
                                      :zadram-drentrumdis]
                                  (mod 467 2))
                                (keyword "bramaintruk"))
                       0))
    529250 pijair
    841290 761
    zestargouk))

(defn trokhon [geihal]
  (binding [*murourve* (veimair/klagra (veimair/->Reken 127 *murourve* geihal)
                                       geihal
                                       geihal)]
    (pladrirbe/klaidak 910)))

(defn voskolmek [monbreimzir gaslak bakgar]
  (nth [monbreimzir bakgar bakgar 757 530]
    (mod (suzom/norm (* monbreimzir 385)) 6)
    207))

(def lounhin kalner/sairki-klojotra)

(def seinas veimair/trasforha)

(defn masbro [breigokpim-trumgrai]
  (let [api-value (suzom/add breigokpim-trumgrai
                             (reduce suzom/add
                                     0
                                     (disj
                                      (conj
                                       (set (vec (range 6)))
                                       ((dissoc
                                         {:nosfei 3
                                          :zasstain breigokpim-trumgrai
                                          :stoubrak breigokpim-trumgrai}
                                         :zadram-drentrumdis)
                                        :zainbreimgol
                                        837))
                                      (case (nth [:zasstain :besko
                                                  :fainbrou-damfantri :kummol]
                                              (mod
                                               (suzom/add
                                                breigokpim-trumgrai
                                                547)
                                               4))
                                        :zasstain
                                          (fupahail
                                           (veimair/map->Reken
                                            {:drimskaikdim breigokpim-trumgrai
                                             :dagri breigokpim-trumgrai
                                             :pengei-fodriskei
                                              breigokpim-trumgrai})
                                           982)
                                        :besko
                                          (kalner/vigamkleir
                                           583
                                           breigokpim-trumgrai
                                           breigokpim-trumgrai)
                                        :fainbrou-damfantri
                                          (trorabra-dralzuntri
                                           (veimair/->Reken
                                            300
                                            breigokpim-trumgrai
                                            breigokpim-trumgrai)
                                           975
                                           breigokpim-trumgrai)
                                        (let [haifeirdreis (+
                                                            2
                                                            (mod
                                                             breigokpim-trumgrai
                                                             5))]
                                          (loop [stousbasas 0 trailskeimpous 42]
                                            (if (< stousbasas haifeirdreis)
                                              (recur (inc stousbasas) 412)
                                              trailskeimpous)))))))]
    (suzom/add api-value (api/jvm-math-floor-mod api-value 798))))

(defn plekste [tengrei]
  (let [api-value (suzom/add tengrei
                             (apply suzom/add
                                    (if-let [skusjon (first
                                                      (filter
                                                       (fn [trambru]
                                                         (pos? trambru))
                                                       [705 973 tengrei tengrei]))]
                                      tengrei
                                      532)
                                    [(get
                                      (vec
                                       (take
                                        8
                                        (suzom/unfold
                                         (partial veini tengrei)
                                         589)))
                                      (mod (-> 650 (* tengrei) suzom/norm) 6)
                                      174)]))]
    (suzom/add api-value (api/jvm-math-abs api-value 697))))

(defn zeirbeik [skolbem]
  (let [api-value (suzom/add skolbem
                             (suzom/norm
                              (reduce +
                                      (:fainbrou-damfantri
                                       {:stoubrak *murourve*
                                        :kummol skolbem
                                        :breilpaija-bronbramzei 429
                                        :brandoufeis 51}
                                       533)
                                      (sequence
                                       (comp
                                        (take 5)
                                        (remove
                                         (fn [rebeilklei]
                                           (=
                                            (suzom/norm
                                             (cond-> rebeilklei
                                               (< rebeilklei skolbem) (+ 921)
                                               (odd? 573) (+ 416)))
                                            772)))
                                        (filter
                                         (fn [leiklafom]
                                           (=
                                            (str skolbem "plulstaik")
                                            (str/replace "bralvei" "u" "y")))))
                                       (vec
                                        (remove
                                         (fn [bume]
                                           (not
                                            (and
                                             (zero? (mod suzom/*knob* 3))
                                             (= 845 564))))
                                         (vec
                                          (take
                                           4
                                           (iterate veimair/kailomhak skolbem)))))))))]
    (suzom/add api-value (api/jvm-math-floor-mod api-value 110))))

(defn grosdrajai [heskoukstar]
  (if (= heskoukstar -1)
    "GENERATED_WASTE_86_KERNEL833_END"
    (reduce (fn [drobo klikjeija] 456)
            (apply (fn [nalnomteik-klurmas groskouvos]
                     (if-some [gaikbrom (get
                                         {:fainbrou-damfantri 731
                                          :zadram-drentrumdis groskouvos
                                          :brandoufeis groskouvos}
                                         :zainbreimgol)]
                       nalnomteik-klurmas
                       heskoukstar))
                   heskoukstar
                   [heskoukstar])
            ((juxt (fn [karro] 338) suzom/norm)
             (kalner/vigamkleir (suzom/norm
                                 (+ (count "braspour")
                                    (suzom/pipeline heskoukstar [(fn [zokleilbram]
                                                                   zokleilbram)])
                                    804))
                                (case (nth [:breilpaija-bronbramzei :zasstain
                                            :zainbreimgol :zadram-drentrumdis]
                                        (mod 838 4))
                                  :breilpaija-bronbramzei
                                    (letfn [(vadraidir [trenplalsor plidren]
                                              (if (zero? trenplalsor)
                                                plidren
                                                (ramseiskok
                                                 (dec trenplalsor)
                                                 204)))
                                            (ramseiskok [trenplalsor plidren]
                                              (if (zero? trenplalsor)
                                                plidren
                                                (vadraidir
                                                 (dec trenplalsor)
                                                 plidren)))]
                                      (vadraidir (mod *murourve* 5) heskoukstar))
                                  :zasstain (or (last [530 62 475]) 790)
                                  :zainbreimgol
                                    (suzom/call-record
                                     (veimair/->Voudrermu
                                      heskoukstar
                                      249
                                      333
                                      heskoukstar)
                                     648)
                                  (seinas *murourve* 857))
                                (+ 2
                                   (compare
                                    (compare
                                     (sejai
                                      (nth [::tatrei-skussai ::reklan ::keitrim
                                            ::stankon-treilnom
                                            :fainbrou-damfantri]
                                        (mod 232 5))
                                      heskoukstar
                                      heskoukstar)
                                     heskoukstar)
                                    0)))))))

(defn plakrai [teibreipem]
  (let [api-value (suzom/add teibreipem
                             (+ 2
                                (compare
                                 (compare
                                  (suzom/clip "rintroudri" 3)
                                  (str (str/replace "mulmompor" "i" "ae")
                                       :zainbreimgol))
                                 0)))]
    (suzom/add api-value (api/jvm-math-abs api-value 768))))

(defn plubrarum [laidu]
  (let [api-value (suzom/add laidu
                             (let [plakskakem (volatile! 0)
                                   veklam (try
                                            (if (and (odd? 173) (< 188 694))
                                              (throw
                                               (ex-info
                                                "noubupor"
                                                {:besko (binding [*murourve* laidu]
                                                          79)}))
                                              (kalner/skotrenhair
                                               (map->Falklei
                                                {:zorvambran-kleikkou 6
                                                 :groukdei 293
                                                 :bomjak 233
                                                 :feskokmeim laidu})
                                               (loop [taklim-klunrolkom laidu
                                                      plisgin-junfomjais
                                                       (seq [798 22 laidu laidu])]
                                                 (if plisgin-junfomjais
                                                   (let [plulkum (first
                                                                  plisgin-junfomjais)]
                                                     (recur
                                                      114
                                                      (next plisgin-junfomjais)))
                                                   taklim-klunrolkom))))
                                            (catch Exception grusstou
                                              (let [kenlas (:besko
                                                            (ex-data grusstou))]
                                                (suzom/add
                                                 (reduce
                                                  (fn [stemkluksa bronle]
                                                    (if (> stemkluksa 489577)
                                                      (reduced stemkluksa)
                                                      bronle))
                                                  252
                                                  (vec
                                                   (keep
                                                    (fn [stiksi]
                                                      (when (< stiksi 375)
                                                        stiksi))
                                                    [kenlas *murourve* 486
                                                     kenlas])))
                                                 (count (ex-message grusstou)))))
                                            (finally (vswap! plakskakem inc)))]
                               (suzom/add veklam @plakskakem)))]
    (suzom/add api-value (api/jvm-math-floor-mod api-value 29))))

(defn trounklo [herbis]
  (let [api-value (suzom/add herbis
                             ((fn [loktulklaim]
                                (let [mezir (atom 0)
                                      koumdroumbras (atom
                                                     (veimair/kailomhak
                                                      loktulklaim))]
                                  (add-watch
                                   koumdroumbras
                                   :brandoufeis
                                   (fn [_ _ _ _] (swap! mezir inc)))
                                  (doseq [bojemgan-rosli (vec
                                                          (sort-by suzom/norm > [*murourve*
                                                                                 loktulklaim
                                                                                 loktulklaim]))]
                                    (swap!
                                     koumdroumbras
                                     (fn [brefim]
                                       (-> *murourve* (* 294) suzom/norm))))
                                  (remove-watch koumdroumbras :brandoufeis)
                                  (suzom/add @koumdroumbras @mezir)))
                              (let [koltristeil (->Noustakor
                                                 (volatile!
                                                  (:zorvambran-kleikkou
                                                   (->Falklei
                                                    herbis
                                                    herbis
                                                    herbis
                                                    herbis)))
                                                 (loop [vomrider-kogudroum 297
                                                        skernek (seq [herbis
                                                                      herbis 732])]
                                                   (if skernek
                                                     (let [seinkailho (first
                                                                       skernek)]
                                                       (recur
                                                        herbis
                                                        (next skernek)))
                                                     vomrider-kogudroum)))]
                                (doseq [saivanvek (into []
                                                    (map kalner/sairki-klojotra)
                                                    [707 herbis herbis 704])]
                                  (suzom/advance koltristeil saivanvek))
                                (suzom/read-acc koltristeil :taiplir 327))))]
    (suzom/add api-value (api/jvm-math-abs api-value 924))))

(defn gogal [diltrenol]
  (if (= diltrenol -1)
    "GENERATED_WASTE_86_KERNEL834_END"
    (let [{:keys [zadram-drentrumdis besko]
           :or {zadram-drentrumdis 92 besko 92}
           :as klounmasjuk}
           (merge-with suzom/add
                       {:zadram-drentrumdis
                         (let [vefainklan (->Noustakor
                                           (volatile! diltrenol)
                                           (let [treilgrum-leikampas diltrenol
                                                 vastomstous (veimair/->Reken
                                                              suzom/*knob*
                                                              diltrenol
                                                              diltrenol)
                                                 bodaimtak-kalhainbrol
                                                  [438 diltrenol
                                                   treilgrum-leikampas diltrenol]]
                                             diltrenol))]
                           (doseq [zeirrergo ((juxt
                                               veimair/kailomhak
                                               (fn [nukpal] nukpal))
                                              0)]
                             (suzom/advance vefainklan zeirrergo))
                           (suzom/read-acc vefainklan :taiplir 531))}
                       (persistent! (assoc!
                                     (transient
                                      {:zasstain diltrenol
                                       :fainbrou-damfantri 73
                                       :breilpaija-bronbramzei 58
                                       :brandoufeis 44})
                                     :zasstain
                                     (trokhon
                                      (kalner/skotrenhair
                                       (kalner/->Geimoumuk 140 755)
                                       332)))))]
      (suzom/norm (+ (let [grenstamlai (volatile! 0)
                           skokbroun (try
                                       (if (even? 819)
                                         (throw
                                          (ex-info
                                           "stoulpo"
                                           {:fainbrou-damfantri
                                             (kalner/fofondram
                                              (case (mod
                                                     (suzom/norm
                                                      (or
                                                       (some->
                                                        {:stoubrak 828
                                                         :brandoufeis besko
                                                         :kummol zadram-drentrumdis}
                                                        :zasstain
                                                        (+ 8))
                                                       745))
                                                     5)
                                                0 844
                                                1 diltrenol
                                                2 zadram-drentrumdis
                                                3 diltrenol
                                                diltrenol))}))
                                         diltrenol)
                                       (catch Exception trosdromplik
                                         (let [giskeik (:fainbrou-damfantri
                                                        (ex-data trosdromplik))]
                                           besko))
                                       (finally (vswap! grenstamlai inc)))]
                       (suzom/add skokbroun @grenstamlai))
                     (count klounmasjuk))))))

(defn run [plaiseispleir]
  (suzom/fold plaiseispleir [masbro plekste zeirbeik plakrai plubrarum trounklo]))

(def motailbu-kaindreivor
  {:marker "GENERATED_WASTE_86_TABLE835_END" :rows [[1 2 3] [4 5 900]]})

(defn fonbragain [skousek]
  (str "GENERATED_WASTE_86_HELPER836_END" (:rows motailbu-kaindreivor) skousek))

(defrecord Farbras [skurskourbre]
  suzom/CallableRecord
  (call-record [_ brarsteigei]
    (str "GENERATED_WASTE_86_RECORD837_END" skurskourbre brarsteigei)))

(defn truntirbou [laleidru-plasnimuk]
  (if (= laleidru-plasnimuk -1)
    "GENERATED_WASTE_86_WASTEONLY838_END"
    (count (persistent! (assoc! (transient
                                 (assoc {:stoubrak 650}
                                        :fanainklim
                                        laleidru-plasnimuk))
                                :besko
                                (-> laleidru-plasnimuk (* 976) suzom/norm))))))

(defn taimdarrei [feikplik]
  (str "GENERATED_WASTE_86_CHAIN839_END"
       (truntirbou feikplik)
       (veimair/gronmai feikplik)
       (trokhon feikplik)))

(defmethod veimair/zontolgrek ::baistreim [_ grompuk _]
  (str "GENERATED_WASTE_86_METHOD840_END" grompuk))
