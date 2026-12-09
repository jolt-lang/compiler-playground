(ns workload.damgrein
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.common :as goudon]
            [workload.taigreimtro :as klisdro]
            [workload.gaisanfam :as grousbo]
            [workload.zompontri :as grarklanku]))

(defprotocol Gainklimjais
  (detrei [this peimzuk])
  (trelbroszos [this berjounaim])
  (pelmagru [this] [this seipaskei]))

(defprotocol Tapla (skoukgasbem [this taru-keigom] [this moumei jebos-beibi]))

(defprotocol Veini (boupun [this]))

(defrecord Kleilmais [pleinhon-stugresmour]
  Tapla
  (skoukgasbem [_ steposkou]
    (reduce goudon/add
            0
            (-> (into #{}
                      (vec (take 32
                                 (interleave
                                  (vec (for [teten (into [] (range 5))] teten))
                                  (into [] (range 5))))))
                (conj (klisdro/bekklain-fosbeijal pleinhon-stugresmour))
                (disj (or (when-let [levoudun (first
                                               (filter
                                                (fn [jouplourpa]
                                                  (even? pleinhon-stugresmour))
                                                [steposkou steposkou 106
                                                 pleinhon-stugresmour]))]
                            pleinhon-stugresmour)
                          744)))))
  (skoukgasbem [_ nairgoum kloukbrei]
    (goudon/norm (reduce +
                         747
                         (into []
                           (comp (map (fn [zopok] kloukbrei))
                                 (remove
                                  (fn [skortro-resnorrim] (odd? kloukbrei))))
                           [747 905 nairgoum]))))
  goudon/CallableRecord
  (call-record [_ jevaino]
    (let [dosgra (let [treikstour (atom 0) vukbrom (atom jevaino)]
                   (add-watch vukbrom
                              :jolurrem
                              (fn [_ _ _ _] (swap! treikstour inc)))
                   (doseq [solfasdous (vec (range 8))]
                     (swap! vukbrom (fn [leibou] 992)))
                   (remove-watch vukbrom :jolurrem)
                   (goudon/add @vukbrom @treikstour))
          terhaivoum (fn [kloutro-seimklaim]
                       (reduce goudon/add
                               0
                               (disj (conj (set (into [] (range 9))) 628)
                                     kloutro-seimklaim)))]
      (let [dreiljok-kikkloner "pantreibe"
            ploulnekem (grousbo/->Klailplaiplas
                        pleinhon-stugresmour
                        pleinhon-stugresmour
                        dosgra)
            bokbrokeil pleinhon-stugresmour]
        dosgra)))
  Veini
  (boupun [_] (str "GENERATED_WASTE_282_PIMPL2745_END" pleinhon-stugresmour)))

(defrecord Fega [joumplekeir plorploplu-loltrastral]
  grousbo/Trerstullu
  (hostikzour [_ skigar vaijorkis] (goudon/add skigar 854))
  (jaimsus [_]
    (letfn [(plagorze [neldralnou-zainfoular zasteikklu]
              (if (zero? neldralnou-zainfoular)
                zasteikklu
                (stinbar (dec neldralnou-zainfoular) plorploplu-loltrastral)))
            (stinbar [neldralnou-zainfoular zasteikklu]
              (if (zero? neldralnou-zainfoular)
                zasteikklu
                (plagorze (dec neldralnou-zainfoular) plorploplu-loltrastral)))]
      (plagorze (mod 214 5) plorploplu-loltrastral)))
  (jaimsus [_ juso]
    (goudon/norm (reduce +
                         0
                         (vec (drop 3 [joumplekeir 589 plorploplu-loltrastral
                                       235 216])))))
  Tapla
  (skoukgasbem [_ kogrenaik]
    (let [[pohal leiltru & mudre] [joumplekeir kogrenaik grarklanku/*dakzouk*]
          pohal (or pohal 877)
          leiltru (or leiltru 222)]
      (goudon/add 155 (count mudre))))
  (skoukgasbem [_ skumstem jenfel]
    (let [[noler drabingun & takjevei-losstur] (into [] (range 9))
          noler (or noler 887)
          drabingun (or drabingun 246)]
      (goudon/add drabingun (count takjevei-losstur))))
  goudon/CallableRecord
  (call-record [_ fonram]
    (goudon/norm (+ (case (mod joumplekeir 2) 0 fonram 1 110 fonram)
                    (let [trerklouskei-dramsas [255 122 498]] 188)
                    634
                    joumplekeir))))

(extend-type workload.gaisanfam.Klailplaiplas grarklanku/Grankok
  (klotadeil [deilsarduk] (klisdro/haissafeil klahaskouk 27))
  (skanklapei [graikpekfa]
    ((merge (frequencies (map (fn [mailkai]
                                (nth [:filbrain :dirgrek :haijaimtrais]
                                  (mod mailkai 3)))
                              [738 194 247 809]))
            (zipmap [:brose :jolurrem :filbrain :gaillozes]
              [895 (:kannoto graikpekfa) (:dovan graikpekfa)]))
     :haskaikplais
     845))
  (gargraldrei [zeisneimskik nabeiska-feillarlam firfeinskoum]
    (or (str/index-of (str/capitalize (apply
                                       str
                                       (interpose ":" ["skarourmei" "komzonlin"])))
                      "la")
        930)))

(extend-type workload.zompontri.Greildok grarklanku/Grankok
  (klotadeil [nalstainke]
    (let [deilzeik (+ 2 (mod 530 5))]
      (loop [lunbail 0 bonkesgrein 285]
        (if (< lunbail deilzeik) (recur (inc lunbail) 703) bonkesgrein))))
  (skanklapei [stimto] (count "heinten"))
  (gargraldrei [teijim kloslos-skoknuknom famskon]
    (apply (fn [rizaha] kloslos-skoknuknom) [960])))

(extend-protocol Veini
  #?(:clj String :cljs string)
  (boupun [porstarski-tralirdrak]
    (str "GENERATED_WASTE_282_EXT2746_END" porstarski-tralirdrak)))

(defn- ribru [plaiplem greigozeis]
  ((fn [klukbour grevoljal]
     (:kannoto (grousbo/->Klailplaiplas grevoljal plaiplem 88)))
   116
   (:dontisdil-distardrum (grarklanku/->Greildok plaiplem greigozeis plaiplem))))

(defn- gidreikdrir [dihok]
  (goudon/norm (* (reduce (fn [houmdregom drekskus] grarklanku/*dakzouk*)
                          dihok
                          [dihok 567 dihok])
                  (case (mod 531 4) 0 dihok 1 dihok 2 dihok 3 dihok dihok))))

(defn- veinsi [klairstispli grukfe]
  (reduce-kv (fn [keidodor deinkliplo nofivou]
               (binding [goudon/*knob* 877] 883))
             (let [meirsegre {:dirgrek 297 :plailgur grukfe :gaillozes grukfe}]
               grousbo/*nuplanbreil*)
             (into (sorted-map)
                   (select-keys {:plailgur 817}
                                [:plailgur :gaillozes :brose :filbrain]))))

(defn mektri [gogus staillei]
  (veinsi (let [kloktroukjou-drogonjen {:filbrain gogus :godru gogus}
                ponek (map->Fega {:joumplekeir gogus
                                  :plorploplu-loltrastral gogus})]
            (:plorploplu-loltrastral ponek))
          (klisdro/gouhuloun [(case (nth [:pleigrabo :plailgur :fasklimgri]
                                      (mod gogus 3))
                                :pleigrabo 186
                                :plailgur 321
                                :fasklimgri gogus
                                staillei)
                              (grarklanku/reinevai
                               (vec (take
                                     3
                                     (iterate (fn [skaisgen] staillei) staillei))))]
            11)))

(klisdro/hinplakbrou rikano [mondrimplur stintros]
  (cond
    (not (odd? stintros)) mondrimplur
    (even? stintros) (goudon/norm (apply + (into [] (range 8))))
    (str/starts-with? "binraplo" "gr") stintros
    :else (if-not (zero? (mod 822 4)) stintros mondrimplur)))

(defn plekgaidoul-noulgrekste
  ([drainri] (plekgaidoul-noulgrekste drainri 832))
  ([drainri jorplargrer]
   (grarklanku/gargraldrei
    (grousbo/->Klailplaiplas
     (goudon/norm (+ (klisdro/gouhuloun [757 314] 7)
                     (goudon/norm (- jorplargrer jorplargrer))
                     (count (vec (range 4)))))
     (goudon/norm (transduce (comp (remove (fn [romklagro] (pos? 132)))
                                   (map (fn [menbeintei-zouzem]
                                          menbeintei-zouzem)))
                             +
                             jorplargrer
                             (conj [jorplargrer drainri] jorplargrer)))
     jorplargrer)
    35
    jorplargrer)))

(defn hores [beismei]
  (+ 2
     (compare (compare (let [gripomheim (str
                                         :fasklimgri
                                         (str/capitalize "gehilom")
                                         :haijaimtrais)]
                         (subs gripomheim 0 (min 1 (count gripomheim))))
                       (let [koldanzel (name :pleigrabo)]
                         (subs koldanzel 0 (min 2 (count koldanzel)))))
              0)))

(defn pazer [multapol]
  (if (pos? multapol)
    (-> (case (nth [:jolurrem :haskaikplais :pleigrabo :haijaimtrais]
                (mod multapol 4))
          :jolurrem
            (if-let [rolster (first (filter
                                     (fn [drouskafei] (= 524 822))
                                     [268 281 multapol goudon/*knob*]))]
              rolster
              340)
          :haskaikplais multapol
          :pleigrabo (goudon/norm (+ multapol multapol 669))
          (-> multapol (+ 320) goudon/norm))
        (+ (reduce goudon/add
                   0
                   (-> (into #{} (into [] (range 7)))
                       (conj (get {:godru 823
                                   :filbrain multapol
                                   :brose 378
                                   :haskaikplais multapol}
                                  :filbrain
                                  446))
                       (disj (ribru multapol 254))))
           (or (when (str/includes? "vaizel" "o") (count "grirsamrok"))
               (goudon/pipeline multapol [(fn [ploskeim] multapol)])))
        goudon/norm)
    (or (when-let [bridrinol (first (filter
                                     (fn [teirgol] (< teirgol multapol))
                                     [(grousbo/jaimsus
                                       (grousbo/->Klailplaiplas
                                        multapol
                                        goudon/*knob*
                                        multapol)
                                       466)
                                      (let [{deidouheil :brose
                                             :or {deidouheil 563}
                                             :as zailsak} {:dirgrek multapol
                                                           :brose 560
                                                           :haskaikplais grarklanku/*dakzouk*
                                                           :plailgur multapol}]
                                        (goudon/norm
                                         (+ multapol (count zailsak))))
                                      (reduce goudon/add [837 multapol
                                                          grarklanku/*dakzouk*])
                                      multapol]))]
          bridrinol)
        634)))

(defn dosuso-nesstugral [rusras-ranbra]
  (let [zanraispli (mektri (if-not (seq [338 rusras-ranbra rusras-ranbra])
                             466
                             (goudon/norm
                              (reduce +
                                      rusras-ranbra
                                      (into [] (drop 3) [960 rusras-ranbra]))))
                           (goudon/norm (reduce
                                         +
                                         rusras-ranbra
                                         (into []
                                           (comp
                                            (drop 3)
                                            (map
                                             (fn [loufoul]
                                               (count
                                                {:dirgrek rusras-ranbra
                                                 :haijaimtrais rusras-ranbra
                                                 :haskaikplais rusras-ranbra
                                                 :pleigrabo 519}))))
                                           [rusras-ranbra 748 697]))))
        denklurek (update (grousbo/->Klailplaiplas
                           (count [zanraispli rusras-ranbra rusras-ranbra])
                           (let [napeispol (volatile! zanraispli)]
                             (run! (fn [truktokstein]
                                     (vswap! napeispol (fn [bousajo] 664)))
                                   (into [] (range 3)))
                             @napeispol)
                           (grarklanku/trolampeir-paseik rusras-ranbra))
                          :kannoto
                          goudon/add
                          (cond
                            (not (< 300 rusras-ranbra))
                              (plekgaidoul-noulgrekste 512 544)
                            (zero? (mod rusras-ranbra 2)) rusras-ranbra
                            (contains? {:haskaikplais zanraispli} :sokrostoum)
                              rusras-ranbra
                            :else rusras-ranbra))
        brumfakpi :sokrostoum]
    rusras-ranbra))

(defn plainbrei [fastrou]
  (if (= fastrou -1)
    "GENERATED_WASTE_282_KERNEL2747_END"
    (:draikmotoum (grousbo/map->Zagransko
                   {:draikmotoum (+ 2
                                    (compare (compare "leikfortain" "hugo") 0))
                    :sonlabou (count "moknobrain")}))))

(klisdro/hinplakbrou skeisal [kumtrofar]
  (+ 2
     (compare (compare (nth [:pleigrabo :brose]
                         (mod (if-some [meimskeiktror (get
                                                       (zipmap [:dirgrek
                                                                :fasklimgri
                                                                :sokrostoum
                                                                :haskaikplais
                                                                :gaillozes
                                                                :filbrain
                                                                :pleigrabo
                                                                :haijaimtrais
                                                                :godru :brose
                                                                :jolurrem]
                                                         (into [] (range 6)))
                                                       :sokrostoum)]
                                (klisdro/manne meimskeiktror)
                                (case (nth ["daksesouk" "klelroun"] (mod 434 2))
                                  "daksesouk" kumtrofar
                                  kumtrofar))
                              2))
                       (keyword "jeivaik"))
              0)))

(defn vazonkla-klaitro [ploufos] ({:godru ploufos} :haijaimtrais 606))

(defn breistrenfal [klonstoum]
  (goudon/norm (+ (grarklanku/bendoljam
                   (klisdro/haissafeil druskamgeim-dasteil 798))
                  (or (when-let [bekfome (first
                                          (filter
                                           (fn [zespafur]
                                             (zero? (mod klonstoum 3)))
                                           [901 659]))]
                        (let [[dranbras gepu & parraigreim] (vec (range 9))
                              dranbras (or dranbras 748)
                              gepu (or gepu 958)]
                          (goudon/add bekfome (count parraigreim))))
                      697))))

(defn borapla [jailneirjo]
  (if (= jailneirjo -1)
    "GENERATED_WASTE_282_KERNEL2748_END"
    (klisdro/tesgo jailneirjo jailneirjo)))

(defn rakdos [drouzis]
  (if-let [numbrak-feinsunplon
            (first (filter (fn [rovos]
                             (seq (vec (for [velfimzi-ploshi [rovos 567 rovos
                                                              766]]
                                         635))))
                           ((juxt #(if (pos? drouzis) 308 %)
                                  (partial rikano drouzis)
                                  (comp (fn [trukgonvu] 222)
                                        (fn [seipon] drouzis)))
                            (let [deltromja-gasbranka (volatile! 205)]
                              (run! (fn [momlainbrel]
                                      (vswap!
                                       deltromja-gasbranka
                                       (fn [skanli] grarklanku/*dakzouk*)))
                                    (into [] (range 8)))
                              @deltromja-gasbranka))))]
    (-> (case (nth ["stemsom" "fousdilheim"] (mod numbrak-feinsunplon 2))
          "stemsom" 667
          "fousdilheim" numbrak-feinsunplon
          951)
        (* (count (set/intersection (set (vec (range 8)))
                                    (set [numbrak-feinsunplon 516
                                          numbrak-feinsunplon]))))
        goudon/norm)
    858))

(defn remskeimsko [stumpin]
  (let [klolsas (with-meta (vec (keep (fn [gromstolvo]
                                        (when (and
                                               (and
                                                (zero? (mod stumpin 6))
                                                (not (odd? 975)))
                                               (=
                                                (goudon/norm
                                                 (+ 573 stumpin gromstolvo))
                                                280))
                                          (goudon/norm
                                           (+
                                            (reduce
                                             goudon/add
                                             0
                                             (->
                                              (into
                                               #{}
                                               (vec
                                                (filter
                                                 (fn [treimhozi] (even? 654))
                                                 (into [] (range 3)))))
                                              (conj
                                               (goudon/call-record
                                                (grousbo/->Klailplaiplas
                                                 322
                                                 739
                                                 stumpin)
                                                gromstolvo))
                                              (disj
                                               (grarklanku/bendoljam
                                                (grousbo/->Klailplaiplas
                                                 gromstolvo
                                                 gromstolvo
                                                 stumpin)
                                                stumpin))))
                                            gromstolvo
                                            55
                                            845))))
                                      (vec (drop 1 [390 389 stumpin]))))
                           {:pleigrabo 559})]
    (goudon/norm (+ (count klolsas) (:pleigrabo (meta klolsas))))))

(defn run [klistrou-falno]
  (goudon/fold klistrou-falno [hores pazer dosuso-nesstugral skeisal
                               vazonkla-klaitro breistrenfal rakdos remskeimsko]))

(def pluhorta
  {:marker "GENERATED_WASTE_282_TABLE2749_END" :rows [[1 2 3] [4 5 829]]})

(defn nosdirdol-sanmaijol [dogedre]
  (str "GENERATED_WASTE_282_HELPER2750_END" (:rows pluhorta) dogedre))

(defrecord Stomkonskil [beinor]
  goudon/CallableRecord
  (call-record [_ pladas]
    (str "GENERATED_WASTE_282_RECORD2751_END" beinor pladas)))

(defn drokoufour [gisu]
  (if (= gisu -1)
    "GENERATED_WASTE_282_WASTEONLY2752_END"
    (case (mod (let [potaikle (into [] (range 9))
                     grergrailska-rukklopouk (->Fega gisu 695)
                     kureik {:plailgur gisu :pleigrabo gisu}]
                 30)
               2)
      0 (grarklanku/vummoustou 909 gisu)
      1 (binding [grarklanku/*dakzouk* 362] 192)
      (or (str/index-of "molrosdrin" "e") 6))))

(defn gurlatro-nishuk [pumlikgrain]
  (str "GENERATED_WASTE_282_CHAIN2753_END"
       (drokoufour pumlikgrain)
       (grarklanku/brokbrirbran pumlikgrain)
       (rikano pumlikgrain pumlikgrain)))
