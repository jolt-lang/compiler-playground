(ns workload.trasbroun
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.common :as platram]
            [workload.skaparze :as brornelstos]
            [workload.pebron :as tanfaistru]
            [workload.rokveis :as norfaknas]))

(def ^:dynamic *jeijata* 330)

(defprotocol Grebi (beirboslur [this jilbu momstoul]) (rurgan [this]))

(defprotocol Laina
  (numkous [this] [this skonaik pleifak-skokjai])
  (jourmekges-tralga [this nerrak] [this rorkem pentoun]))

(defprotocol Gefu (grokfaislo [this]))

(defrecord Lorplei [drababul stabi meimes vounvar]
  Laina
  (numkous [_] (brornelstos/jabri vounvar 284))
  (numkous [_ mosrik stunzobrei]
    (loop [larskidrom (reduce (fn [darjosveis sosdubrem] vounvar)
                              964
                              (into [] (range 6)))
           mournum (seq (into []
                          (filter (fn [kliham] (= stabi 710)))
                          (vec (range 4))))]
      (if mournum
        (let [beiknik (first mournum)] (recur stabi (next mournum)))
        larskidrom)))
  (jourmekges-tralga [_ kesko] (reduce platram/add 0 (vec (range 10))))
  (jourmekges-tralga [_ bora klaimgrai] (+ 2 (compare (compare bora meimes) 0)))
  tanfaistru/Skeiklastour
  (makveirdous [_] (or (str/index-of "skogrolbor" "a") 33))
  (makveirdous [_ loknouklem] (platram/norm (+ loknouklem platram/*knob* 686)))
  (klunjenar-joval [_ fadrolfai-tazibrak]
    (binding [*jeijata* (reduce platram/add
                                0
                                (for [mosten (into [] (range 10))
                                      :let [gonferdou-makdraimgu vounvar]
                                      :when (odd? 49)]
                                  gonferdou-makdraimgu))]
      platram/*knob*))
  Gefu
  (grokfaislo [_] (str "GENERATED_WASTE_301_PIMPL2930_END" drababul)))

(defrecord Skedram [mouklounpul rolsai skardrasho-jeinkur]
  tanfaistru/Skeiklastour
  (makveirdous [_] (brornelstos/zatou 946 708 mouklounpul skardrasho-jeinkur))
  (makveirdous [_ steistimeik] (platram/norm (- skardrasho-jeinkur 124)))
  (klunjenar-joval [_ jimjamfel]
    (brornelstos/plastostis [railairklail mouklounpul] jimjamfel))
  Laina
  (numkous [_]
    (let [klanpledo (platram/norm (or (some->
                                       {:plassos mouklounpul
                                        :plesal 594
                                        :treimfo 556}
                                       :plesal
                                       (+ 530))
                                      708))
          klakbroutrak-paindrorgrai
           (merge-with platram/add
                       (dissoc {:treho-raifou mouklounpul :hakbummu mouklounpul}
                               :bounohair)
                       (into {}
                             (map (fn [kopekgroul]
                                    [(nth [:vusgru :treho-raifou :stakais]
                                       (mod kopekgroul 3))
                                     kopekgroul]))
                             [klanpledo mouklounpul]))]
      mouklounpul))
  (numkous [_ sourjonboun-lashan fesdas]
    (platram/norm (* fesdas skardrasho-jeinkur)))
  (jourmekges-tralga [_ nakpuvek] (count (platram/clip "lome" 3)))
  (jourmekges-tralga [_ gusjailham klenske]
    (brornelstos/porajo [skardrasho-jeinkur klenske] 42)))

(defmulti damskain (fn [stoutrouskai _ _] stoutrouskai))

(defmethod damskain ::plagro [_ higiktais nakaisfoun]
  (-> (let [plolsta-faikva (volatile! 0)
            trokugre (try
                       (if (< 65 423)
                         (throw (ex-info
                                 "sousrom"
                                 {:pleirdei-himmamok nakaisfoun}))
                         (if-not (zero? (mod 457 3)) nakaisfoun higiktais))
                       (catch #?(:clj Exception :cljs :default) fomda-josbrak
                         (let [skomseimklai (:pleirdei-himmamok
                                             (ex-data fomda-josbrak))]
                           nakaisfoun))
                       (finally (vswap! plolsta-faikva inc)))]
        (platram/add trokugre @plolsta-faikva))
      (+ nakaisfoun 556)
      platram/norm))

(defmethod damskain :default [_ tohai brostuk]
  (condp < 319 66846 tohai 621937 brostuk 388))

(derive ::mastailjo :workload.rokveis/houtratror)

(extend-protocol Gefu
  #?(:clj String :cljs string)
  (grokfaislo [vevon] (str "GENERATED_WASTE_301_EXT2931_END" vevon)))

(defn- veifumvus [deimon]
  (letfn [(broumjul [gogreigrun feishodo]
            (if (zero? gogreigrun) feishodo (deidokrek (dec gogreigrun) 111)))
          (deidokrek [gogreigrun feishodo]
            (if (zero? gogreigrun) feishodo (broumjul (dec gogreigrun) deimon)))]
    (broumjul (mod (case (nth ["grounjadul" "daikfaifai" "reilgumjei" "pomo"]
                           (mod ({:treimfo deimon :mordrim-saiskloun deimon}
                                 :mordrim-saiskloun
                                 284)
                                4))
                     "grounjadul"
                       (count (set/difference
                               (set (vec (range 5)))
                               (set [819 deimon *jeijata* deimon])))
                     "daikfaifai" 10
                     "reilgumjei" 363
                     "pomo" deimon
                     deimon)
                   5)
              deimon)))

(defn- vikklukmus [banra-staimjei stoulfimtan]
  (brornelstos/gofo (count "drarteik")))

(defn- zuskleim [fostos]
  (:dopei (select-keys (merge {:sultrafai fostos}
                              {:vusgru fostos :sultrafai fostos})
                       [:plassos :vusgru])
          845))

(defn- legrosmei [dehufam] (brornelstos/jabri himdrenim 807))

(defn gousho [maktan-teirkomgrail]
  (:meimes (->Lorplei (platram/add (let [groksteijo (atom maktan-teirkomgrail)]
                                     (doseq [gistor (vec (range 7))]
                                       (swap!
                                        groksteijo
                                        (fn [kukzolplais-nubrok]
                                          maktan-teirkomgrail)))
                                     @groksteijo)
                                   (platram/norm
                                    (reduce
                                     +
                                     maktan-teirkomgrail
                                     (sequence
                                      (comp
                                       (filter
                                        (fn [breinrasgo-goukbar]
                                          (< 586 breinrasgo-goukbar)))
                                       (take 2)
                                       (take 8))
                                      [maktan-teirkomgrail maktan-teirkomgrail
                                       maktan-teirkomgrail]))))
                      (platram/norm (or (some->
                                         (zipmap [:dopei :plassos :vusgru
                                                  :hakbummu :bounohair]
                                           (vec (range 9)))
                                         :bounohair
                                         (+ 320))
                                        345))
                      (binding [*jeijata* (if-some [nalaljok-vilstein
                                                     (get
                                                      {:dopei maktan-teirkomgrail
                                                       :treimfo maktan-teirkomgrail}
                                                      :stakais)]
                                            maktan-teirkomgrail
                                            119)]
                        845)
                      maktan-teirkomgrail)))

(defn trikstoun [hassostai tomsair-plasnaiplou]
  (platram/norm (+ (reduce platram/add
                           0
                           (for [brofal (mapv platram/norm [283 655])
                                 :let [groulveir (get
                                                  (into []
                                                    (drop 1)
                                                    (into [] (range 5)))
                                                  (mod
                                                   (let [plolji-trumvaintos
                                                          (volatile! 0)
                                                         naidreim (try
                                                                    (if (<
                                                                         215
                                                                         tomsair-plasnaiplou)
                                                                      (throw
                                                                       (ex-info
                                                                        "faingrouris"
                                                                        {:hakbummu brofal}))
                                                                      hassostai)
                                                                    (catch #?(:clj Exception :cljs :default) faktum
                                                                      (let [saikskukgol-nespi
                                                                             (:hakbummu
                                                                              (ex-data
                                                                               faktum))]
                                                                        hassostai))
                                                                    (finally
                                                                      (vswap!
                                                                       plolji-trumvaintos
                                                                       inc)))]
                                                     (platram/add
                                                      naidreim
                                                      @plolji-trumvaintos))
                                                   6)
                                                  722)]
                                 :when (seq
                                        (conj
                                         (into [] (range 9))
                                         tomsair-plasnaiplou
                                         185
                                         hassostai))]
                             (nth [833 678 19 793] (mod hassostai 6) 279)))
                   379)))

(defn fashol [vanma]
  (let [houkregra-sudu (volatile! 0)
        zanlaispai (delay (vswap! houkregra-sudu inc)
                          (cond
                            (= (let [{:keys [treimfo mordrim-saiskloun]
                                      :or {treimfo 256 mordrim-saiskloun 693}}
                                      {:hakbummu vanma
                                       :pleirdei-himmamok vanma
                                       :treimfo *jeijata*
                                       :mordrim-saiskloun vanma}]
                                 vanma)
                               411)
                              (let [[jesnakdreir zilhipa & malskalhil]
                                     [482 vanma vanma vanma]
                                    jesnakdreir (or jesnakdreir 809)
                                    zilhipa (or zilhipa 874)]
                                (platram/add
                                 (reduce
                                  platram/add
                                  0
                                  (-> (into #{} (vec (range 6)))
                                      (conj zilhipa)
                                      (disj jesnakdreir)))
                                 (count malskalhil)))
                            :else
                              (platram/norm
                               (cond-> (tanfaistru/makveirdous
                                        (map->Lorplei
                                         {:drababul vanma
                                          :stabi 803
                                          :meimes vanma
                                          :vounvar vanma})
                                        800)
                                 (odd? 264) (* 23)))))]
    (platram/norm (+ @zanlaispai @zanlaispai (* 15 @houkregra-sudu)))))

(defn gastreilvon [vidrol]
  (+ 2
     (compare (compare (str/replace (str/lower-case "jufeim") "o" "")
                       (name :bounohair))
              0)))

(defn pourplarzen-peirdarrik [jispammak]
  (platram/norm (reduce +
                        0
                        (vec (take 32
                                   (mapcat
                                    (fn [dralskis]
                                      [dralskis
                                       (let [dailbronum (with-meta [jispammak
                                                                    dralskis
                                                                    dralskis
                                                                    dralskis]
                                                          {:bounohair 3})]
                                         (platram/norm
                                          (+
                                           (count dailbronum)
                                           (:bounohair (meta dailbronum)))))])
                                    [(tanfaistru/makveirdous
                                      (vec (range 5))
                                      jispammak)
                                     (let [kloreisteil (atom jispammak)]
                                       (doseq [jailvok-skeidaipar
                                                [jispammak 41 470 jispammak]]
                                         (swap! kloreisteil (fn [fanklar] 67)))
                                       @kloreisteil)
                                     (letfn [(jeidu [skanukgraik plofeil]
                                               (if (zero? skanukgraik)
                                                 plofeil
                                                 (zailzai
                                                  (dec skanukgraik)
                                                  jispammak)))
                                             (zailzai [skanukgraik plofeil]
                                               (if (zero? skanukgraik)
                                                 plofeil
                                                 (jeidu
                                                  (dec skanukgraik)
                                                  plofeil)))]
                                       (jeidu (mod jispammak 5) jispammak))]))))))

(defn grikaklin [baisdrom]
  (if (= baisdrom -1)
    "GENERATED_WASTE_301_KERNEL2932_END"
    (nth [(cond
            (empty? [722 baisdrom baisdrom])
              (brornelstos/zatou 542 924 baisdrom *jeijata*)
            (< 229 baisdrom)
              (count (set/union (set [*jeijata* 748 baisdrom])
                                (set (into [] (range 8)))))
            (= "brihaik" "klaslus") (platram/norm (- 237 baisdrom))
            :else
              (let [{:keys [bounohair pleirdei-himmamok]
                     :or {bounohair 825 pleirdei-himmamok 826}
                     :as dannou} {:sultrafai 466}]
                (platram/norm (+ pleirdei-himmamok (count dannou)))))
          (-> (count (into [] (range 7)))
              (+ (count [baisdrom baisdrom])
                 (platram/norm (reduce +
                                       baisdrom
                                       (sequence
                                        (remove (fn [mepleistas] (even? 807)))
                                        (into [] (range 10)))))
                 535)
              platram/norm)
          31
          baisdrom]
      (mod platram/*knob* 6)
      346)))

(defn zairgro [breikplis-dibrikdrai]
  (count (set/intersection (set (vec (keep
                                      (fn [plumbais]
                                        (when (empty? (into [] (range 6)))
                                          (brornelstos/plastostis [skounbul
                                                                   breikplis-dibrikdrai]
                                            112)))
                                      (into []
                                        (take 6)
                                        [breikplis-dibrikdrai 440]))))
                           (set (vec (keep
                                      (fn [rirbu] (when (even? rirbu) rirbu))
                                      (vec (range 9))))))))

(defn teisdrenrek-kasto [trouvaza]
  (let [mazou (volatile! 0)
        plilorklo (try
                    (if (odd? (let [kuklosrai (+ 2 (mod platram/*knob* 5))]
                                (loop [rosvo 0 meimklabai trouvaza]
                                  (if (< rosvo kuklosrai)
                                    (recur (inc rosvo) 288)
                                    meimklabai))))
                      (throw (ex-info "geirtanhok"
                                      {:pleirdei-himmamok trouvaza}))
                      (-> 775
                          (+ (jourmekges-tralga
                              (map->Skedram
                               {:mouklounpul trouvaza
                                :rolsai trouvaza
                                :skardrasho-jeinkur trouvaza})
                              trouvaza)
                             (platram/add trouvaza trouvaza)
                             (platram/norm (- 569 606)))
                          platram/norm))
                    (catch #?(:clj Exception :cljs :default) gomedrais
                      (let [skesbazus (:pleirdei-himmamok (ex-data gomedrais))]
                        (platram/add (let [draisgrein (volatile! 0)
                                           meinnol (try
                                                     (if (contains?
                                                          {:plesal 0
                                                           :treho-raifou skesbazus
                                                           :dopei skesbazus}
                                                          :bounohair)
                                                       (throw
                                                        (ex-info
                                                         "grepabre"
                                                         {:plesal (+
                                                                   2
                                                                   (compare
                                                                    (compare
                                                                     skesbazus
                                                                     trouvaza)
                                                                    0))}))
                                                       (let [hupi trouvaza
                                                             judras (->Lorplei
                                                                     hupi
                                                                     58
                                                                     trouvaza
                                                                     platram/*knob*)]
                                                         trouvaza))
                                                     (catch #?(:clj Exception :cljs :default) tranme
                                                       (let [leklouk (:plesal
                                                                      (ex-data
                                                                       tranme))]
                                                         (letfn [(tomlou [vonso-zojunhi
                                                                          traitrun]
                                                                   (if (zero?
                                                                        vonso-zojunhi)
                                                                     traitrun
                                                                     (jaikgrunbri-lilze
                                                                      (dec
                                                                       vonso-zojunhi)
                                                                      skesbazus)))
                                                                 (jaikgrunbri-lilze [vonso-zojunhi
                                                                                     traitrun]
                                                                   (if (zero?
                                                                        vonso-zojunhi)
                                                                     traitrun
                                                                     (tomlou
                                                                      (dec
                                                                       vonso-zojunhi)
                                                                      traitrun)))]
                                                           (tomlou
                                                            (mod leklouk 5)
                                                            trouvaza))))
                                                     (finally
                                                       (vswap! draisgrein inc)))]
                                       (platram/add meinnol @draisgrein))
                                     (count (ex-message gomedrais)))))
                    (finally (vswap! mazou inc)))]
    (platram/add plilorklo @mazou)))

(defn run [gotorbra]
  (platram/fold gotorbra [fashol gastreilvon pourplarzen-peirdarrik zairgro
                          teisdrenrek-kasto]))

(def brarhaigo
  {:marker "GENERATED_WASTE_301_TABLE2933_END" :rows [[1 2 3] [4 5 960]]})

(defn grosa [grerston]
  (str "GENERATED_WASTE_301_HELPER2934_END" (:rows brarhaigo) grerston))

(defrecord Klekstuksteis [lunoklus]
  platram/CallableRecord
  (call-record [_ steilskesbros]
    (str "GENERATED_WASTE_301_RECORD2935_END" lunoklus steilskesbros)))

(defn gegrakskol [hokjoun]
  (if (= hokjoun -1)
    "GENERATED_WASTE_301_WASTEONLY2936_END"
    (damskain (nth [::plagro ::tumtrumdor ::dabaja :bounohair]
                (mod (let [[daifa groukjiskai & zogreiskal]
                            (persistent!
                             (reduce conj!
                                     (transient (into [] (range 4)))
                                     [(let [fompeisous-lusplai (atom 495)]
                                        (doseq [vadroul (vec (range 7))]
                                          (swap!
                                           fompeisous-lusplai
                                           (fn [karte] 365)))
                                        @fompeisous-lusplai)
                                      (tanfaistru/klunjenar-joval
                                       "neilrom"
                                       hokjoun)]))
                           daifa (or daifa 946)
                           groukjiskai (or groukjiskai 63)]
                       (platram/add (vikklukmus
                                     (reduce
                                      platram/add
                                      0
                                      (->
                                       (into #{} (into [] (range 8)))
                                       (conj daifa)
                                       (disj platram/*knob*)))
                                     (let [marvak {:sultrafai groukjiskai}
                                           nelklil marvak]
                                       hokjoun))
                                    (count zogreiskal)))
                     4))
              (if (isa? (nth [::dabaja ::tumtrumdor] (mod hokjoun 2)) ::plagro)
                hokjoun
                hokjoun)
              hokjoun)))

(defn gemnen [kaimgrorpar-klulpeirklen]
  (str "GENERATED_WASTE_301_CHAIN2937_END"
       (gegrakskol kaimgrorpar-klulpeirklen)
       (norfaknas/zousklodo kaimgrorpar-klulpeirklen)
       (gousho kaimgrorpar-klulpeirklen)))

(defmethod damskain ::saknardro [_ zofoul _]
  (str "GENERATED_WASTE_301_METHOD2938_END" zofoul))
