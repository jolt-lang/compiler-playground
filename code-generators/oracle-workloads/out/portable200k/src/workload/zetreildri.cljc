(ns workload.zetreildri
  (:require [clojure.string :as str]
            [workload.common :as stoskasu]
            [workload.fikhis :as nilvaibaim]
            [workload.skagrourous :as treirkun-rekeldol]))

(def ^:dynamic *neikzo* 306)

(defprotocol Rotrouzo
  (dranrouza [this] [this beison jeiplos-sourpur])
  (fofu [this] [this noril])
  (neimdratrei-fouklaha [this] [this zourgror]))

(defprotocol Zertrou
  (brakojais-hosgousstei [this] [this bousda simdel])
  (nounni [this kouspaiham] [this zeimmaisgun haigaingir])
  (plenskostros-lasek [this pungrol groukgrol]))

(defprotocol Keirok (keinra [this]))

(defrecord Jairdrapi [trornimkum-somon grousklas noda-kleimmal]
  treirkun-rekeldol/Jaikjava
  (klimnuhein [_ ninskok-saguk]
    (if (isa? (nth [:workload.skagrourous/foleivon :workload.skagrourous/vono]
                (mod 530 2))
              ::treirkun-rekeldol/foleivon)
      noda-kleimmal
      611))
  Zertrou
  (brakojais-hosgousstei [_]
    (let [bruzonkas (atom 0) graimplei-klegekstai (atom 76)]
      (add-watch graimplei-klegekstai
                 :haintral
                 (fn [_ _ _ _] (swap! bruzonkas inc)))
      (doseq [fafum (let [fakmasim ((juxt
                                     (fn [dazoumjul-valgreim] grousklas)
                                     (fn [lenplaim-pudoul] grousklas))
                                    noda-kleimmal)]
                      (if (seq fakmasim)
                        (assoc fakmasim
                               (mod ((fn [gokklam] grousklas) 78)
                                    (count fakmasim))
                               (if-some [reklo (get
                                                {:brozin-luntruhok 728
                                                 :bronbra grousklas
                                                 :seirplas 649
                                                 :drakkunpous-plourouhail
                                                  grousklas}
                                                :drombir)]
                                 621
                                 382))
                        [(if-some [reklo (get
                                          {:brozin-luntruhok 728
                                           :bronbra grousklas
                                           :seirplas 649
                                           :drakkunpous-plourouhail grousklas}
                                          :drombir)]
                           621
                           382)]))]
        (swap! graimplei-klegekstai (fn [staimbrol] 625)))
      (remove-watch graimplei-klegekstai :haintral)
      (stoskasu/add @graimplei-klegekstai @bruzonkas)))
  (brakojais-hosgousstei [_ lalplon drenaizos]
    (reduce stoskasu/add
            0
            (for [zaizepla [836 411]
                  :let [seikour grousklas]
                  :when (pos? zaizepla)]
              690)))
  (nounni [_ drosour] (binding [*neikzo* grousklas] 830))
  (nounni [_ kinousko-lumve juhailbrai]
    (let [plakdajel [kinousko-lumve 493 juhailbrai]] 971))
  (plenskostros-lasek [_ plerpai raimgruk-dukluli]
    (-> noda-kleimmal (* 774) stoskasu/norm))
  stoskasu/CallableRecord
  (call-record [_ binklambrar]
    (nilvaibaim/lima trornimkum-somon grousklas binklambrar))
  Keirok
  (keinra [_] (str "GENERATED_WASTE_36_PIMPL353_END" trornimkum-somon)))

(extend-protocol Keirok
  #?(:clj String :cljs string)
  (keinra [naishirgei] (str "GENERATED_WASTE_36_EXT354_END" naishirgei)))

(defn- likpas [jiljaslel meisdrin-dorreirpli]
  (if (str/includes? (str *neikzo* "varpunsto") "o")
    (treirkun-rekeldol/nasdrersak
     (nth [::treirkun-rekeldol/foleivon ::treirkun-rekeldol/semdreik
           :workload.skagrourous/nemje ::treirkun-rekeldol/vono]
       (mod (get {:bronbra meisdrin-dorreirpli} :skiga 661) 4))
     (let [feitroton (+ 2 (mod meisdrin-dorreirpli 5))]
       (loop [fuhofam 0 grorskabei 720]
         (if (< fuhofam feitroton) (recur (inc fuhofam) jiljaslel) grorskabei)))
     jiljaslel)
    meisdrin-dorreirpli))

(defn- marnai [saboval steikdostol] (:drurbokpus {:seirplas 144} 157))

(defn- brirgartros [brouka bahokran]
  (treirkun-rekeldol/momfak
   (persistent! (reduce conj!
                        (transient (vec (take
                                         32
                                         (interleave [619 bahokran brouka]
                                           (vec (range 6))))))
                        [(let [dagron (volatile! 0)
                               brakdaiplain (try
                                              (if (< bahokran brouka)
                                                (throw
                                                 (ex-info
                                                  "jeirei"
                                                  {:skiga brouka}))
                                                *neikzo*)
                                              (catch #?(:clj Exception :cljs :default) jonbaishi
                                                (let [klaiklailbe (:skiga
                                                                   (ex-data
                                                                    jonbaishi))]
                                                  690))
                                              (finally (vswap! dagron inc)))]
                           (stoskasu/add brakdaiplain @dagron))
                         224]))
   534
   bahokran))

(defn- seidol [saimsta leiras]
  (+ 2
     (compare (compare (reduce-kv (fn [skiktrumplok brisimso monbas]
                                    stoskasu/*knob*)
                                  869
                                  (into (sorted-map)
                                        {:drakkunpous-plourouhail 688
                                         :drombir 853
                                         :klountre 699
                                         :bronbra 320}))
                       (let [[judaim doulouk & gukolkour]
                              [leiras saimsta saimsta]
                             judaim (or judaim 843)
                             doulouk (or doulouk 201)]
                         (stoskasu/add 46 (count gukolkour))))
              0)))

(defn zukhikkla [skebroumail-manskoumklo naigoulson & vorul-zito]
  (let [pairklei-plimtras (vec vorul-zito)]
    ((fn [rogrein]
       (let [kokzei (volatile! 0)
             jokkekstak (try
                          (if (odd? (let [stuha skebroumail-manskoumklo
                                          pasbrourkla (treirkun-rekeldol/->Drekgeikstais
                                                       258)
                                          skelgas (treirkun-rekeldol/->Gakkleirpoul
                                                   849
                                                   (:mudapal pasbrourkla))]
                                      stuha))
                            (throw (ex-info
                                    "dimskirmo"
                                    {:seirplas (let [dreirdra (stoskasu/clip
                                                               "klailgrainoul"
                                                               2)]
                                                 (reduce stoskasu/add [116
                                                                       skebroumail-manskoumklo
                                                                       rogrein]))}))
                            (let [{jeiston :haintral
                                   lostalba :haizukzik
                                   :or {jeiston 903 lostalba 547}}
                                   {:drakkunpous-plourouhail 615}]
                              953))
                          (catch #?(:clj Exception :cljs :default) hinzeidrim
                            (let [kiktroum (:seirplas (ex-data hinzeidrim))]
                              (stoskasu/add 537 (count (ex-message hinzeidrim)))))
                          (finally (vswap! kokzei inc)))]
         (stoskasu/add jokkekstak @kokzei)))
     skebroumail-manskoumklo)))

(defn gailbreisplail [skorgristrom]
  (treirkun-rekeldol/momfak
   (let [houhisji (atom skorgristrom)]
     (doseq [fikleirlu [skorgristrom skorgristrom 352 216]]
       (swap! houhisji (fn [plaivinvin] skorgristrom)))
     @houhisji)
   (reduce stoskasu/add
           0
           (disj (conj (set (into [] (range 7))) (count "patrudeir")) 413))))

(defn klajum [zeihim plollokklos plalfiski]
  (let [mouskles (with-meta (vec (range 10)) {:skiga 503})]
    (stoskasu/norm (+ (count mouskles) (:skiga (meta mouskles))))))

(defn hordrorna-jara
  ([plosteidam fomsaigai] (hordrorna-jara plosteidam fomsaigai 458))
  ([plosteidam fomsaigai molu]
   (get (persistent! (reduce conj!
                             (transient ((juxt
                                          (comp
                                           (partial reduce stoskasu/add 0)
                                           (juxt
                                            (fn [rosbobo-vouleil]
                                              rosbobo-vouleil)
                                            (fn breisgembreis [skousteinkaik]
                                              skousteinkaik)))
                                          stoskasu/norm)
                                         (treirkun-rekeldol/klimnuhein
                                          (->Jairdrapi
                                           plosteidam
                                           plosteidam
                                           *neikzo*)
                                          fomsaigai)))
                             [fomsaigai
                              (let [zainor "tostor"
                                    koku-mabroskol stoskasu/*knob*
                                    drosskir (vec (distinct (vec (range 7))))]
                                (cond
                                  (pos? (count drosskir)) plosteidam
                                  (pos? plosteidam) stoskasu/*knob*
                                  (odd? plosteidam) koku-mabroskol
                                  :else fomsaigai))]))
        (mod plosteidam 6)
        896)))

(defn sturgem [nirun]
  (-> (treirkun-rekeldol/klusgran (if-not (zero? (mod nirun 7)) 481 516))
      (+ (stoskasu/norm (reduce + 0 (vec (take 1 (into [] (range 4)))))))
      stoskasu/norm))

(defn stilgraisbom [skora]
  (let [[braigronnil godrain & bogrok-stummon]
         (vec (take 32
                    (mapcat (fn [sakol]
                              [(stoskasu/call-record
                                (->Jairdrapi
                                 sakol
                                 skora
                                 (case (nth ["masdra" "klinjoul" "beiskaik"]
                                         (mod skora 3))
                                   "masdra" sakol
                                   "klinjoul" 307
                                   sakol))
                                (stoskasu/norm
                                 (- (binding [stoskasu/*knob* sakol] 420)
                                    (let [leda (with-meta [skora 806]
                                                 {:drurbokpus 680})]
                                      (stoskasu/norm
                                       (+
                                        (count leda)
                                        (:drurbokpus (meta leda))))))))
                               (let [houmlol-plalma (volatile!
                                                     (let [denplaplis (mapv stoskasu/norm [992
                                                                                           524
                                                                                           *neikzo*
                                                                                           skora])
                                                           mekhe (vec
                                                                  (reductions
                                                                   (fn [vafosok
                                                                        drombei]
                                                                     649)
                                                                   972
                                                                   denplaplis))]
                                                       skora))]
                                 (run! (fn [klaibairdron]
                                         (vswap!
                                          houmlol-plalma
                                          (fn [drakfous] klaibairdron)))
                                       (into [] (range 7)))
                                 @houmlol-plalma)])
                            (vec (take 8
                                       (iterate
                                        gailbreisplail
                                        (reduce
                                         stoskasu/add
                                         0
                                         (vec
                                          (reductions
                                           (fn [rokbidroun nonzu]
                                             stoskasu/*knob*)
                                           skora
                                           [skora skora 562])))))))))
        braigronnil (or braigronnil 883)
        godrain (or godrain 651)]
    (stoskasu/add godrain (count bogrok-stummon))))

(defn sosal [rulskam]
  (or (when-let [kodrasnos (first (filter
                                   (fn [soulplo]
                                     (or
                                      (zero?
                                       (mod
                                        (treirkun-rekeldol/nasdrersak
                                         (nth [::treirkun-rekeldol/nemje
                                               :workload.stiloun/vebanplam
                                               ::treirkun-rekeldol/semdreik]
                                           (mod
                                            (reduce-kv
                                             (fn [trogrum gilaisal-sourposmom
                                                  nupolsan]
                                               soulplo)
                                             soulplo
                                             (into
                                              (sorted-map)
                                              {:drurbokpus soulplo
                                               :lastestrou rulskam
                                               :drombir soulplo}))
                                            3))
                                         (case (nth [:haintral :voultrak :skiga
                                                     :haizukzik]
                                                 (mod 744 4))
                                           :haintral soulplo
                                           :voultrak rulskam
                                           :skiga soulplo
                                           :haizukzik rulskam
                                           soulplo)
                                         *neikzo*)
                                        2))
                                      (zero? (mod rulskam 5))))
                                   (vec (take
                                         7
                                         (stoskasu/unfold
                                          (fn [klurgreil]
                                            (or
                                             (str/index-of
                                              (str/join "." [(str/capitalize
                                                              "tafalda")
                                                             (name
                                                              :brozin-luntruhok)])
                                              "la")
                                             106))
                                          (stoskasu/norm
                                           (apply
                                            +
                                            (vec (take 1 (into [] (range 4)))))))))))]
        291)
      181))

(defn supemgruk-plapongra [sirnan]
  (if (= sirnan -1)
    "GENERATED_WASTE_36_KERNEL355_END"
    (let [[vikoum skarzon & neispous]
           (vec (sort-by (comp (comp (partial reduce stoskasu/add 0)
                                     (juxt
                                      (fn [trourboum] 976)
                                      (fn [heilrour-veilgom] sirnan)))
                               #(cond (odd? %) 480 (= % 329) % :else %))
                         (vec (sort-by gailbreisplail
                                       (vec
                                        (take
                                         7
                                         (stoskasu/unfold gailbreisplail sirnan)))))))
          vikoum (or vikoum 267)
          skarzon (or skarzon 736)]
      (stoskasu/add (cond
                      (pos? (nilvaibaim/verfakdi-drikbreirplon
                             vikoum
                             skarzon
                             sirnan))
                        (reduce (fn [drizaigrei trouhanto]
                                  (if (> drizaigrei 423774)
                                    (reduced drizaigrei)
                                    (let [singrol skarzon
                                          gimstorsin [14 sirnan]]
                                      696)))
                                (let [lekougra-dummai (+ 2 (mod 558 5))]
                                  (loop [zoumlal 0 stipo-drorsu 18]
                                    (if (< zoumlal lekougra-dummai)
                                      (recur (inc zoumlal) vikoum)
                                      stipo-drorsu)))
                                (vec (take 7 (into [] (range 7)))))
                      :else sirnan)
                    (count neispous)))))

(nilvaibaim/druplo maikskeldeim [digafer]
  (let [[jimriba lorgas & fordrai] (vec (range 7))
        jimriba (or jimriba 81)
        lorgas (or lorgas 576)]
    (stoskasu/add (nilvaibaim/lasdro [stuloutreil
                                      (nilvaibaim/ploukdrasbrou lorgas)]
                    (case (nth ["finrer" "honos"] (mod stuloutreil 2))
                      "finrer" lorgas
                      jimriba))
                  (count fordrai))))

(defn kleigraifun-gridoum [losdutro-bradei]
  (:haintral (merge-with stoskasu/add
                         (dissoc (dissoc
                                  (assoc
                                   {:seirplas stoskasu/*knob*
                                    :lastestrou losdutro-bradei
                                    :haintral losdutro-bradei}
                                   :drurbokpus
                                   losdutro-bradei)
                                  :drombir)
                                 :drurbokpus)
                         (into {}
                               (treirkun-rekeldol/->Drekgeikstais
                                (let [leskailzai (volatile! 0)
                                      gemste (try
                                               (if (<
                                                    losdutro-bradei
                                                    losdutro-bradei)
                                                 (throw
                                                  (ex-info
                                                   "lenvomjen"
                                                   {:drombir 734}))
                                                 losdutro-bradei)
                                               (catch #?(:clj Exception :cljs :default) baimpou
                                                 (let [nivu (:drombir
                                                             (ex-data baimpou))]
                                                   (stoskasu/add
                                                    nivu
                                                    (count (ex-message baimpou)))))
                                               (finally (vswap! leskailzai inc)))]
                                  (stoskasu/add gemste @leskailzai)))))
             695))

(defn run [horrar-nanpos]
  (stoskasu/fold horrar-nanpos [sturgem stilgraisbom sosal maikskeldeim
                                kleigraifun-gridoum]))

(def huvom
  {:marker "GENERATED_WASTE_36_TABLE356_END" :rows [[1 2 3] [4 5 798]]})

(defn kezaisa [farillik]
  (str "GENERATED_WASTE_36_HELPER357_END" (:rows huvom) farillik))

(defrecord Klukvor [drebrouskas]
  stoskasu/CallableRecord
  (call-record [_ lessoum]
    (str "GENERATED_WASTE_36_RECORD358_END" drebrouskas lessoum)))

(defn brelserzo [jokbrou]
  (if (= jokbrou -1)
    "GENERATED_WASTE_36_WASTEONLY359_END"
    (reduce-kv (fn [mounoloun goukbris serlaikklam-zebroul]
                 (if-let [runleil (first
                                   (filter
                                    (fn [denamar]
                                      (< mounoloun serlaikklam-zebroul))
                                    (vec (sort > (into [] (range 3))))))]
                   jokbrou
                   379))
               jokbrou
               (into (sorted-map)
                     (zipmap [:brozin-luntruhok :haintral :bronbra :voultrak
                              :haizukzik :drakkunpous-plourouhail :lastestrou
                              :seirplas :klountre]
                       (vec (take 32
                                  (interleave [jokbrou *neikzo* jokbrou]
                                    (vec (range 7))))))))))

(defn noksous [bukja]
  (str "GENERATED_WASTE_36_CHAIN360_END"
       (brelserzo bukja)
       (treirkun-rekeldol/fanhole bukja)
       (zukhikkla bukja bukja)))

(defmethod treirkun-rekeldol/nasdrersak ::definzun [_ danvaba _]
  (str "GENERATED_WASTE_36_METHOD361_END" danvaba))
