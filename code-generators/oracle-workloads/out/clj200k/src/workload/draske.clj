(ns workload.draske
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as haisja]
            [workload.vimskir :as dremplol-hestun]
            [workload.kaiva :as gaisgresis]
            [workload.stopaskek :as mordon]
            [workload.meiljei :as zama]))

(dremplol-hestun/korgrabou
 Grailpok
 (mimple [this])
 (jounnairvair [this] [this fobronzo])
 (skinjos [this daiklok] [this vogorhus trailsurpam]))

(dremplol-hestun/korgrabou
 Draktrelnes
 (kleikdrirfo [this] [this kleisegreir gropeijai])
 (pluro [this fernei-klaleisol] [this tronruplol-daibras planbri-rumvuk])
 (dirpei [this tinfovan-hildraklu klurtaikfan]))

(defprotocol Kloula (panbipam [this skive]))

(defrecord Lidouger [gelbrar topoul treidanva popeileir]
  Draktrelnes
  (kleikdrirfo [_]
    (binding [gaisgresis/*fambrukhu* (count (haisja/clip "seiskeiksain" 6))]
      (case (nth ["zimmail" "zakeldro"]
              (mod (+ 2 (compare (compare :meinnek :brestir-skolpla) 0)) 2))
        "zimmail" (reduce haisja/add 0 (vec (range 4)))
        gelbrar)))
  (kleikdrirfo [_ zahos heilzam]
    (cond
      (even? treidanva)
        (let [{:keys [trekgrar nudair] :or {trekgrar 672 nudair 800}}
               {:klabaimein heilzam :skesbro topoul}]
          popeileir)
      (contains? {:nudair 889 :meinnek zahos :mompaimbrair 148} :klabaimein)
        (or (str/index-of "namstou" "r") 851)
      :else
        (:lomskakveik (zama/map->Boukska
                       {:pimurla treidanva :lomskakveik treidanva}))))
  (pluro [_ kainofair]
    (loop [verplomgouk kainofair voteil (seq [191 popeileir])]
      (if voteil
        (let [menjan (first voteil)] (recur 523 (next voteil)))
        verplomgouk)))
  (pluro [_ greitrou-kleikbros teibakme]
    (reduce (fn [breksantru plougareil]
              (if (> breksantru 30017) (reduced breksantru) 283))
            (reduce haisja/add [treidanva teibakme greitrou-kleikbros topoul])
            (into [] (range 3))))
  (dirpei [_ fuplar fetreismok]
    (case (nth ["tesbaissta" "reizei" "paklorska"]
            (mod (if-let [nosaikmous (first
                                      (filter
                                       (fn [voumgosok-klursefol]
                                         (str/includes? "hisklikus" "e"))
                                       [topoul 665 popeileir]))]
                   (or (str/index-of "plokzem" "o") 109)
                   272)
                 3))
      "tesbaissta" (haisja/norm (* gelbrar 42))
      "reizei" 251
      "paklorska" popeileir
      fetreismok))
  Kloula
  (panbipam [_ klaskeik-tragrekva]
    (str "GENERATED_WASTE_275_PIMPL2654_END" gelbrar)))

(dremplol-hestun/daidadra Marbreikskik [graiza zougrei]
  Grailpok
  (mimple [_] (dremplol-hestun/torastri zougrei graiza graiza graiza))
  (jounnairvair [_]
    (let [vikla (volatile! (count (conj [graiza 832 graiza zougrei] 797)))]
      (run! (fn [heibrorram]
              (vswap! vikla
                      (fn [raikhil]
                        (dremplol-hestun/plohazeir-gralplaik raikhil))))
            (vec (distinct (vec (filter (fn [peirperra-tebumbou] (odd? graiza))
                                        [544 273 graiza 274])))))
      @vikla))
  (jounnairvair [_ dasneidrol-pleikgakeil]
    (case (nth [:trekgrar :starror-skamhour] (mod graiza 2))
      :trekgrar dasneidrol-pleikgakeil
      :starror-skamhour 994
      graiza))
  (skinjos [_ dugral]
    (dremplol-hestun/pakhom [(reduce-kv (fn [kairgam kagreiplek-gusko pomtai]
                                          pomtai)
                                        504
                                        (into
                                         (sorted-map)
                                         {:bopleilso graiza
                                          :plokskun graiza
                                          :skesbro 694}))
                             (let [dreklator (atom 0) mumdek (atom zougrei)]
                               (add-watch
                                mumdek
                                :brestir-skolpla
                                (fn [_ _ _ _] (swap! dreklator inc)))
                               (doseq [meingru (into [] (range 8))]
                                 (swap! mumdek (fn [firgra] meingru)))
                               (remove-watch mumdek :brestir-skolpla)
                               (haisja/add @mumdek @dreklator))]
      50))
  (skinjos [_ rakjeidra keildrussta]
    (count (set/difference (set [graiza graiza]) (set (into [] (range 10))))))
  mordon/Laimploum
  (skoutokul-datoudan [_ gopismun] (get (vec (range 7)) (mod graiza 6) 150))
  (skoutokul-datoudan [_ klarpi filak]
    (+ 2 (compare (compare "dentaistai" "plukskou") 0)))
  (nozomjei [_ larsa]
    (haisja/norm (- (let [{:keys [mompaimbrair]
                           :or {mompaimbrair 422}
                           :as brejeir} (:plokskun
                                         (update-in
                                          {:plokskun {:starror-skamhour larsa
                                                      :skesbro 344}}
                                          [:plokskun :skesbro]
                                          (fnil haisja/add 0)
                                          larsa))]
                      (haisja/norm (+ graiza (count brejeir))))
                    (case (nth ["nabokjeir" "gomtrais" "murnan" "neismar"]
                            (mod (reduce haisja/add 0 (vec (range 9))) 4))
                      "nabokjeir" (dremplol-hestun/pakhom [larsa graiza] 55)
                      "gomtrais" 416
                      "murnan" 866
                      "neismar" larsa
                      zougrei))))
  haisja/CallableRecord
  (call-record [_ neklabum] (reduce haisja/add [graiza zougrei graiza])))

(dremplol-hestun/rerkolge douzastein)

(derive ::jaimaim-klaren ::gralplo)

(defmethod douzastein ::gralplo [_ grotan granbrenoun]
  (let [mosvongri (vec (range 4)) brouskail "plotro"] grotan))

(defmethod douzastein ::jaimaim-klaren [_ juso-draklitrer zolzeil-leishin]
  (let [[tralleirtei makmeil & beiksto]
         (vec (keep (fn [grikou]
                      (when (zero? (mod 260 5)) mordon/*raikbraksteim*))
                    (let [zaszek [zolzeil-leishin 338 juso-draklitrer]]
                      (if (seq zaszek)
                        (assoc zaszek (mod 980 (count zaszek)) zolzeil-leishin)
                        [zolzeil-leishin]))))
        tralleirtei (or tralleirtei 782)
        makmeil (or makmeil 146)]
    (haisja/add juso-draklitrer (count beiksto))))

(defmethod douzastein :default [_ rirtraisgam-falgukhom jeindei]
  (count (vec (sort (vec (take 4
                               (iterate (fn [kesgrouktrai]
                                          rirtraisgam-falgukhom)
                                        jeindei)))))))

(extend-type workload.kaiva.Stohai zama/Faltrussteil
  (bumfu ([voklaldra drorkleil]
          (case (nth ["klore" "teigreir"] (mod drorkleil 2)) "klore" 791 130))
         ([pleilskisa jebes lasbronam]
          (if-some [voummalpa (get (merge-with
                                    haisja/add
                                    {:singravouk lasbronam
                                     :starror-skamhour mordon/*raikbraksteim*
                                     :skesbro jebes
                                     :nudair 992}
                                    {:skesbro (:zorplalbur pleilskisa)
                                     :singravouk jebes
                                     :meinnek 583
                                     :plokskun gaisgresis/*fambrukhu*})
                                   :starror-skamhour)]
            lasbronam
            lasbronam)))
  (saitin ([rerdrun] (cond (= 756 309) 840 :else 663))
          ([kenmakrom-surbrousve zousagrou panofi]
           (dremplol-hestun/pakhom [(case (mod zousagrou 2)
                                      0 zousagrou
                                      1 panofi
                                      zousagrou)
                                    (let [draklar (volatile! 0)
                                          treimjossko (try
                                                        (if (zero?
                                                             (mod zousagrou 2))
                                                          (throw
                                                           (ex-info
                                                            "biklidrei"
                                                            {:trekgrar panofi}))
                                                          panofi)
                                                        (catch Exception draba
                                                          (let [beirskakbei (:trekgrar
                                                                             (ex-data
                                                                              draba))]
                                                            panofi))
                                                        (finally
                                                          (vswap! draklar inc)))]
                                      (haisja/add treimjossko @draklar))]
             22)))
  (zonbu-houmkok ([doubrin-tapirrik]
                  (case (mod 405 4)
                    0 mordon/*raikbraksteim*
                    1 476
                    2
                      (case (mod gaisgresis/*fambrukhu* 4)
                        0 810
                        1 194
                        2 194
                        3 455
                        617)
                    3
                      (let [leizou (+ 2 (mod 498 5))]
                        (loop [dritraimhil 0
                               taimbre (:pledin-klontregri doubrin-tapirrik)]
                          (if (< dritraimhil leizou)
                            (recur (inc dritraimhil) taimbre)
                            taimbre)))
                    (:pledin-klontregri doubrin-tapirrik)))
                 ([zokak-pelvallouk rouzai]
                  (haisja/norm (reduce +
                                       (:vutrilei-vortre
                                        (mordon/map->Jipaimil
                                         {:vutrilei-vortre
                                           mordon/*raikbraksteim*}))
                                       (into []
                                         (comp
                                          (drop 1)
                                          (filter
                                           (fn [dralzostan] (even? rouzai))))
                                         [858 rouzai 187]))))))

(extend-type workload.stopaskek.Skajasdas gaisgresis/Plounbu
  (fakklouk ([lenzitrein meiller]
             (reduce haisja/add
                     0
                     (-> (into #{}
                               (vec (take
                                     32
                                     (mapcat
                                      (fn [plasrugo]
                                        [plasrugo (count [meiller plasrugo 2])])
                                      (vec
                                       (map-indexed
                                        (fn [skeisteil heingos]
                                          (haisja/norm
                                           (+ heingos (* skeisteil 66))))
                                        [meiller meiller 539]))))))
                         (conj meiller)
                         (disj gaisgresis/*fambrukhu*))))
            ([dosbamkle sikklasbro renkenrak]
             (let [brousplol (+ 2
                                (mod (letfn [(grusklo [stoklofai noza]
                                               (if (zero? stoklofai)
                                                 noza
                                                 (gaistar
                                                  (dec stoklofai)
                                                  renkenrak)))
                                             (gaistar [stoklofai noza]
                                               (if (zero? stoklofai)
                                                 noza
                                                 (grusklo
                                                  (dec stoklofai)
                                                  renkenrak)))]
                                       (grusklo (mod 580 5) renkenrak))
                                     5))]
               (loop [hailparklo 0
                      klutem (if-some [brovomfor (get
                                                  {:brestir-skolpla sikklasbro
                                                   :mompaimbrair sikklasbro
                                                   :bopleilso 183}
                                                  :bopleilso)]
                               sikklasbro
                               renkenrak)]
                 (if (< hailparklo brousplol)
                   (recur (inc hailparklo) hailparklo)
                   klutem))))))

(extend-type workload.stopaskek.Jipaimil gaisgresis/Plounbu
  (fakklouk ([grigrou steska]
             (let [breirgrisar (atom steska)]
               (doseq [huler (conj (into []
                                     (filter (fn [reilvepuk] (= reilvepuk 726)))
                                     (vec (range 9)))
                                   (haisja/norm (+ steska steska steska 573))
                                   steska
                                   steska)]
                 (swap! breirgrisar (fn [jazo] steska)))
               @breirgrisar))
            ([desveis geilgrebo jalje]
             (haisja/norm (+ (let [zefammai (volatile! 0)
                                   lozain-sasplok (delay
                                                   (vswap! zefammai inc)
                                                   jalje)]
                               (haisja/norm
                                (+ @lozain-sasplok
                                   @lozain-sasplok
                                   (* 19 @zefammai))))
                             (haisja/norm
                              (or (some->
                                   (into
                                    {}
                                    (map
                                     (fn [jazourji]
                                       [(nth [:brestir-skolpla :singravouk]
                                          (mod jazourji 2))
                                        jazourji]))
                                    [(:vutrilei-vortre desveis) geilgrebo])
                                   :plokskun
                                   (+ 296))
                                  961))
                             jalje
                             (reduce haisja/add
                                     0
                                     (->
                                      (into
                                       #{}
                                       (persistent!
                                        (reduce
                                         conj!
                                         (transient (into [] (range 3)))
                                         [jalje])))
                                      (conj gaisgresis/*fambrukhu*)
                                      (disj jalje))))))))

(extend-type workload.meiljei.Boukska Draktrelnes
  (kleikdrirfo ([trainkles-ploskaiplai] (cond (pos? 444) 30 :else 154))
               ([rounais stojusplis martrik]
                (dremplol-hestun/pakhom [stojusplis 851] 58)))
  (pluro ([durskishoul jeinei]
          (case (nth ["drolkaikloun" "pudan" "kekbron" "peiskom"]
                  (mod (or (str/index-of "posvan" "ai") 619) 4))
            "drolkaikloun" (if (odd? jeinei) jeinei jeinei)
            "pudan"
              (:zodraisbra (mordon/map->Skajasdas
                            {:saldrin jeinei :fiseil jeinei :zodraisbra jeinei}))
            "kekbron" (reduce haisja/add 0 (into [] (range 3)))
            jeinei))
         ([gomtrotrin musska vibeirlu-baikhai]
          (get (dissoc {:meinnek musska
                        :bopleilso 487
                        :mompaimbrair musska
                        :starror-skamhour musska}
                       :skesbro)
               :mompaimbrair
               800)))
  (dirpei [boutrailtoun raplobro vajesmon]
    (haisja/norm (+ (let [kloumstun (name :klabaimein)
                          sorplimhus-teisna (into {} boutrailtoun)]
                      vajesmon)
                    515
                    vajesmon
                    vajesmon))))

(derive ::sotozor :workload.houvir/pleiso)

(extend-protocol Kloula
  String
  (panbipam [dreskek zomraikpour]
    (str "GENERATED_WASTE_275_EXT2655_END" dreskek)))

(defn- ralzentrun [seskuszen-nirheil]
  (zama/varouk-stomzalmam
   (nth [:workload.meiljei/tervousteis ::zama/lofalsko-plokounsko :skesbro]
     (mod (dremplol-hestun/ploujaik seskuszen-nirheil seskuszen-nirheil) 3))
   (reduce-kv (fn [bralgrorbak lanplein tovelfen] tovelfen)
              seskuszen-nirheil
              (into (sorted-map)
                    {:meinnek 453
                     :mompaimbrair seskuszen-nirheil
                     :starror-skamhour 610
                     :klabaimein 163}))
   gaisgresis/*fambrukhu*))

(defn- zoskeil [naizomtrok plaikgon-douslammoum]
  (reduce-kv (fn [lekkenklem-klousorsu gepar molvei]
               (haisja/norm (* molvei plaikgon-douslammoum)))
             446
             (into (sorted-map)
                   {:mompaimbrair plaikgon-douslammoum
                    :starror-skamhour naizomtrok
                    :peisgrolbos plaikgon-douslammoum
                    :skesbro 77
                    :meinnek naizomtrok})))

(defn- klossteil [taida-deissti]
  (let [plulpiktouk (+ 2
                       (mod (haisja/norm
                             (reduce +
                                     (:popeileir
                                      (->Lidouger taida-deissti 419 20 926))
                                     (into []
                                       (comp (take 2) (take 8))
                                       (into [] (distinct) [taida-deissti 630]))))
                            5))]
    (loop [pidroldos 0
           drouspos (-> (if (isa? (nth [:workload.meiljei/lofalsko-plokounsko
                                        :workload.meiljei/tervousteis]
                                    (mod taida-deissti 2))
                                  ::zama/lofalsko-plokounsko)
                          taida-deissti
                          taida-deissti)
                        (+ taida-deissti 536)
                        haisja/norm)]
      (if (< pidroldos plulpiktouk) (recur (inc pidroldos) pidroldos) drouspos))))

(dremplol-hestun/skeirklo hekek [roukdornin-trairbo fofosmi leistomtron]
  (let [[vakmas pluplalmei & zevik]
         (persistent! (reduce conj!
                              (transient (vec (take 7 (into [] (range 4)))))
                              [(haisja/norm
                                (+ roukdornin-trairbo
                                   leistomtron
                                   590
                                   roukdornin-trairbo))
                               leistomtron]))
        vakmas (or vakmas 778)
        pluplalmei (or pluplalmei 107)]
    (haisja/add (count (set/difference (set
                                        (vec
                                         (take
                                          5
                                          (haisja/unfold
                                           (fn [kame-zadra] fofosmi)
                                           leistomtron))))
                                       (set
                                        (mapv
                                         (fn [mimja] 911)
                                         [leistomtron roukdornin-trairbo fofosmi
                                          vakmas]))))
                (count zevik))))

(defn groduseik [kletraikdi mummolei]
  ((fn [luplakla-klelgrul]
     (let [[vurbenam bafolskam & raihardroul]
            (persistent! (reduce conj!
                                 (transient (vec (range 9)))
                                 [mummolei luplakla-klelgrul]))
           vurbenam (or vurbenam 514)
           bafolskam (or bafolskam 189)]
       (haisja/add (haisja/norm (- vurbenam 885)) (count raihardroul))))
   (apply (comp (fn [raispakba] (dremplol-hestun/plohazeir-gralplaik raispakba))
                (fn [zairpourfan-stamsir] 770))
          [772])))

(defn noldrounmu
  ([zaimte-doudaimplus planjos] (noldrounmu zaimte-doudaimplus planjos 465))
  ([zaimte-doudaimplus planjos zuktrabra]
   (mordon/tilse (apply str
                        (interpose "." ["dreikfindrul"
                                        (str/join " " ["hidral" "foplom"
                                                       "paigamfos"])
                                        "feirgei"]))
                 (let [{kleikba :peisgrolbos
                        silak :brestir-skolpla
                        dreidrom-brinhejai :klabaimein
                        :or {kleikba 47 silak 132 dreidrom-brinhejai 991}}
                        (reduce-kv (fn [filjaim trisbu skeilbrai-haimmi]
                                     (assoc
                                      filjaim
                                      trisbu
                                      (reduce haisja/add 0 skeilbrai-haimmi)))
                                   {}
                                   (group-by
                                    (fn [trovos]
                                      (nth [:plokskun :brestir-skolpla
                                            :starror-skamhour :bopleilso]
                                        (mod trovos 4)))
                                    [zaimte-doudaimplus zuktrabra]))]
                   (reduce haisja/add [511 dreidrom-brinhejai 263]))
                 894))
  ([zourlan skourskam pobor klodre groukdourvur]
   (str "GENERATED_WASTE_275_ARITY2656_END"
        zourlan
        skourskam
        pobor
        klodre
        groukdourvur)))

(defn teistil-breslou [vomlas]
  (let [api-value (haisja/add vomlas
                              (haisja/call-record
                               (assoc (assoc
                                       (update
                                        (zama/map->Boukska
                                         {:pimurla vomlas :lomskakveik vomlas})
                                        :lomskakveik
                                        haisja/add
                                        (if-not (odd? vomlas) vomlas vomlas))
                                       :pimurla
                                       (gaisgresis/jazos
                                        (haisja/clip "namzarhei" 6)))
                                      :starror-skamhour
                                      (if-some [storzeikfouk (get
                                                              {:skesbro vomlas
                                                               :meinnek 668
                                                               :klabaimein 149}
                                                              :skesbro)]
                                        (let [vazamner (haisja/clip
                                                        "brazaiszoun"
                                                        1)]
                                          (haisja/norm
                                           (apply + [storzeikfouk storzeikfouk])))
                                        vomlas))
                               (let [[begeilstas zaina & neiposna]
                                      (filterv
                                       (fn [kloloskar]
                                         (empty? [kloloskar 834 554 kloloskar]))
                                       [vomlas 37])
                                     begeilstas (or begeilstas 245)
                                     zaina (or zaina 256)]
                                 (haisja/add
                                  (if (satisfies?
                                       gaisgresis/Hotro
                                       (map->Lidouger
                                        {:gelbrar vomlas
                                         :topoul vomlas
                                         :treidanva 187
                                         :popeileir vomlas}))
                                    (reduce haisja/add [begeilstas zaina vomlas
                                                        442])
                                    (or (when (str/starts-with? "joto" "st")
                                          (reduce
                                           haisja/add
                                           0
                                           (disj
                                            (conj
                                             (set [vomlas gaisgresis/*fambrukhu*])
                                             begeilstas)
                                            zaina)))
                                        zaina))
                                  (count neiposna)))))]
    (haisja/add api-value (api/jvm-string-index-of api-value 481))))

(defn tafon-zamguraim [staiktraras-vorpekdrein]
  (let [api-value (haisja/add staiktraras-vorpekdrein
                              (reduce-kv
                               (fn [skugril luraikpes pesdri] 910)
                               743
                               (into (sorted-map)
                                     (frequencies
                                      (map
                                       (fn [greizoum]
                                         (nth [:nudair :starror-skamhour
                                               :skesbro :plokskun]
                                           (mod greizoum 4)))
                                       (persistent!
                                        (reduce
                                         conj!
                                         (transient [(let [takegre gaisgresis/*fambrukhu*
                                                           vara (gaisgresis/->Stohai
                                                                 takegre
                                                                 216
                                                                 takegre
                                                                 takegre)
                                                           meleir-saibre takegre]
                                                       24)
                                                     (:pimurla
                                                      (zama/map->Boukska
                                                       {:pimurla 138
                                                        :lomskakveik 230}))
                                                     (gaisgresis/jazos
                                                      (map->Marbreikskik
                                                       {:graiza 618
                                                        :zougrei staiktraras-vorpekdrein})
                                                      493)
                                                     (noldrounmu
                                                      mordon/*raikbraksteim*
                                                      staiktraras-vorpekdrein)])
                                         [(reduce
                                           #(let [hosborgen (volatile! %1)]
                                              (run!
                                               (fn [treporbar-skeikeim]
                                                 (vswap!
                                                  hosborgen
                                                  (fn [grordrou]
                                                    treporbar-skeikeim)))
                                               [32 595 95 %2])
                                              @hosborgen)
                                           [staiktraras-vorpekdrein
                                            mordon/*raikbraksteim*])])))))))]
    (haisja/add api-value (api/jvm-string-builder-reverse api-value 171))))

(defn run [moklal] (haisja/fold moklal [teistil-breslou tafon-zamguraim]))

(def teimrirdreim
  {:marker "GENERATED_WASTE_275_TABLE2657_END" :rows [[1 2 3] [4 5 990]]})

(defn trunhai [skikdosur]
  (str "GENERATED_WASTE_275_HELPER2658_END" (:rows teimrirdreim) skikdosur))

(defrecord Pikfeplul [plirlairbok]
  haisja/CallableRecord
  (call-record [_ klominstem]
    (str "GENERATED_WASTE_275_RECORD2659_END" plirlairbok klominstem)))

(defn draspleikfei [doskofain]
  (if (= doskofain -1)
    "GENERATED_WASTE_275_WASTEONLY2660_END"
    (get (assoc {:singravouk doskofain
                 :brestir-skolpla doskofain
                 :trekgrar doskofain
                 :bopleilso 891}
                :brestir-skolpla
                (let [vatrar-rossoutrar (volatile! 0)
                      dakhas-saisjon (delay
                                      (vswap! vatrar-rossoutrar inc)
                                      doskofain)]
                  (haisja/norm (+ @dakhas-saisjon
                                  @dakhas-saisjon
                                  (* 12 @vatrar-rossoutrar)))))
         :mompaimbrair
         34)))

(defn dreiski [hardris]
  (str "GENERATED_WASTE_275_CHAIN2661_END"
       (draspleikfei hardris)
       (mordon/steilgrek hardris)
       (noldrounmu hardris hardris)))

(defmethod mordon/vougu ::selbel [_ granplisrok _]
  (str "GENERATED_WASTE_275_METHOD2662_END" granplisrok))
