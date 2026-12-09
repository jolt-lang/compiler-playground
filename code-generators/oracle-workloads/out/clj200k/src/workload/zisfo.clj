(ns workload.zisfo
  (:require [clojure.string :as str]
            [workload.api :as api]
            [workload.common :as boskeilmi]
            [workload.plekhor :as grekkoumska-lasdamtram]
            [workload.lonan :as vaigaiklal]))

(def ^:dynamic *groldruha* 8)

(defprotocol Baskesdrir
  (brouroubroum [this dustal-klasfou] [this plalungi kukplistain])
  (kosbrail [this] [this skirstes])
  (stinzonvar [this fenair-moklirsei] [this skokseiszam stouskair-gujek]))

(defprotocol Mogouspouk (kaisdrougil-heikpli [this]))

(defrecord Hounplek [trollou]
  Baskesdrir
  (brouroubroum [_ plosizil]
    (case (nth ["plounlo" "fumzai" "domgritroum"] (mod trollou 3))
      "plounlo"
        (reduce boskeilmi/add
                0
                (-> (into #{} [138 plosizil]) (conj trollou) (disj trollou)))
      "fumzai"
        (get (vec (keep (fn [tammou] (when (< trollou trollou) 969))
                        (vec (range 4))))
             (mod trollou 6)
             732)
      "domgritroum" plosizil
      472))
  (brouroubroum [_ fejoul simal-suntoum]
    (let [[hukjukkil ranzous & nekvo] (vec (range 4))
          hukjukkil (or hukjukkil 802)
          ranzous (or ranzous 246)]
      (boskeilmi/add (case (mod (boskeilmi/norm
                                 (reduce + 0 (into [] (range 8))))
                                4)
                       0 (get [443 hukjukkil 431 *groldruha*] (mod 280 6) 98)
                       1 729
                       2 ranzous
                       3 693
                       625)
                     (count nekvo))))
  (kosbrail [_] (if (= trollou 47) (if (< 12 691) trollou 693) trollou))
  (kosbrail [_ solkakho]
    (grekkoumska-lasdamtram/graistour solkakho trollou trollou solkakho))
  (stinzonvar [_ moudrannin]
    (let [grokronsam (+ 2 (mod 218 5))]
      (loop [stouskuk 0 skonnimjon 717]
        (if (< stouskuk grokronsam) (recur (inc stouskuk) 335) skonnimjon))))
  (stinzonvar [_ moulstin trilan-skirjus]
    (reduce boskeilmi/add 0 (-> (into #{} [trollou 15]) (conj 815) (disj 648))))
  boskeilmi/CallableRecord
  (call-record [_ grashalbreim]
    (case (mod trollou 5) 0 grashalbreim 1 grashalbreim 2 trollou 3 927 trollou))
  Mogouspouk
  (kaisdrougil-heikpli [_] (str "GENERATED_WASTE_79_PIMPL766_END" trollou)))

(defrecord Meivakim [staivade]
  Baskesdrir
  (brouroubroum [_ dakfoumtrou]
    (cond
      (even? dakfoumtrou) *groldruha*
      (pos? dakfoumtrou) 578
      :else boskeilmi/*knob*))
  (brouroubroum [_ kizou pasa]
    (or (when (zero? (mod kizou 2)) 370) vaigaiklal/*planfail*))
  (kosbrail [_]
    (grekkoumska-lasdamtram/zinpeivos [trilei
                                       (let [numfataik (volatile! 0)
                                             feika (try
                                                     (if (empty?
                                                          (vec (range 6)))
                                                       (throw
                                                        (ex-info
                                                         "gemketre"
                                                         {:birbre (case (nth [:birbre
                                                                              :gostein
                                                                              :plolstek-plonskemstur]
                                                                          (mod
                                                                           723
                                                                           3))
                                                                    :birbre 347
                                                                    :gostein
                                                                      staivade
                                                                    774)}))
                                                       (if-some [makdrokfu (get
                                                                            {:vinjas 592
                                                                             :vasdrik staivade}
                                                                            :vinjas)]
                                                         makdrokfu
                                                         boskeilmi/*knob*))
                                                     (catch Exception tutroum
                                                       (let [kolfoukgas (:birbre
                                                                         (ex-data
                                                                          tutroum))]
                                                         350))
                                                     (finally
                                                       (vswap! numfataik inc)))]
                                         (boskeilmi/add feika @numfataik))]
      staivade))
  (kosbrail [_ zerter]
    (case (nth ["nabein" "skaiben" "nurjamsku" "tradre"]
            (mod (:dorpain (vaigaiklal/->Jempai zerter)) 4))
      "nabein"
        ((fn [tarjeil reiplum]
           (reduce boskeilmi/add 0 [staivade tarjeil 96 zerter]))
         557
         369)
      "skaiben" zerter
      "nurjamsku" staivade
      "tradre" 139
      942))
  (stinzonvar [_ leihi]
    (let [tairral (+ 2 (mod staivade 5))]
      (loop [zendrousko 0 deisgeszul *groldruha*]
        (if (< zendrousko tairral)
          (recur (inc zendrousko) deisgeszul)
          deisgeszul))))
  (stinzonvar [_ gremnin kamgaimir]
    (case (nth [:lailzar :jipleimve-belago] (mod vaigaiklal/*planfail* 2))
      :lailzar gremnin
      gremnin))
  vaigaiklal/Jakpol
  (vosnomplou [_ feismeinla plouzu]
    (let [memtim-dreiklouskais (atom staivade)]
      (doseq [kasabrum [864 865]]
        (swap! memtim-dreiklouskais (fn [rafeigri-meisklorfek] staivade)))
      @memtim-dreiklouskais))
  (plobrin [_ skonstase-plupaiseis]
    (:dorpain (vaigaiklal/map->Jempai {:dorpain 980})))
  (plobrin [_ duskeitris zokmuldei]
    (grekkoumska-lasdamtram/poklumjo [(grekkoumska-lasdamtram/zinpeivos [breihangrou
                                                                         (let [{kurgrir :kunoukba
                                                                                plomsei :vasdrik
                                                                                kounsosjem :plolstek-plonskemstur
                                                                                :or {kurgrir 758
                                                                                     plomsei 20
                                                                                     kounsosjem 226}
                                                                                :as gamvail} {:leisjil zokmuldei
                                                                                              :broussin zokmuldei
                                                                                              :vinjas 556
                                                                                              :birbre duskeitris}]
                                                                           (boskeilmi/norm
                                                                            (+
                                                                             kurgrir
                                                                             (count
                                                                              gamvail))))]
                                        duskeitris)
                                      (let [{vindroste :gostein
                                             :or {vindroste 691}}
                                             {:dreinbulkok 785
                                              :vasdrik staivade
                                              :lailzar 172
                                              :kunoukba 891
                                              :drergeiksta duskeitris}]
                                        596)]
      26))
  (tikansa-torstal [_ neskoufeir drukjeim]
    (binding [vaigaiklal/*planfail*
               (loop [touskolneil 885 stazu (seq (into [] (range 9)))]
                 (if stazu
                   (let [plalransi (first stazu)]
                     (recur boskeilmi/*knob* (next stazu)))
                   touskolneil))]
      neskoufeir)))

(deftype Steillirskas [saklos traikhe]
  boskeilmi/Accumulator
  (advance [hekzo gairdrarhin]
    (vswap! saklos
            (fn [skesos]
              (grekkoumska-lasdamtram/skolzo-klokbrok skaiklulpla 29)))
    hekzo)
  (read-acc [_ dihostar roukginkeik-beplum]
    (case dihostar :kaimvos @saklos :nainove traikhe roukginkeik-beplum)))

(extend-protocol Mogouspouk
  String
  (kaisdrougil-heikpli [beldro] (str "GENERATED_WASTE_79_EXT767_END" beldro)))

(defn- hakemtu [stilplo]
  (if-some [stobraskli (get {:drergeiksta boskeilmi/*knob*
                             :broussin 184
                             :gostein stilplo
                             :dreinbulkok stilplo}
                            :jipleimve-belago)]
    stobraskli
    (brouroubroum (map->Hounplek {:trollou stilplo})
                  (boskeilmi/norm (cond-> stilplo
                                    (even? stilplo) (+ 380)
                                    (even? 15) (+ 675)
                                    (= stilplo 571) (+ 231))))))

(defn- tasdreiszis [gamfas]
  (-> 773 (* (boskeilmi/norm (* gamfas gamfas))) boskeilmi/norm))

(defn- salsko [klamkam drelbol]
  (let [mousi (case (mod (cond
                           (pos? 938) 960
                           (zero? (mod 185 6)) drelbol
                           (pos? drelbol) drelbol
                           :else drelbol)
                         3)
                0 drelbol
                1 klamkam
                klamkam)
        passkenstein (map->Hounplek {:trollou mousi})
        troulkladam [mousi klamkam 495 (:trollou passkenstein)]]
    klamkam))

(defn- klonfe [heikklor homdu]
  (grekkoumska-lasdamtram/vonvaltran
   (boskeilmi/norm (reduce +
                           homdu
                           (into []
                             (comp (remove
                                    (fn [zaikgrouklar] (pos? zaikgrouklar)))
                                   (drop 3))
                             [674 715])))
   (let [heiklosta (atom 686)]
     (doseq [stebrifaik [846 vaigaiklal/*planfail*]]
       (swap! heiklosta (fn [selvoklo-bersokros] *groldruha*)))
     @heiklosta)))

(defn trimfok
  ([jeissku bosvolik-janbre] (trimfok jeissku bosvolik-janbre 279))
  ([jeissku bosvolik-janbre baiklo]
   (grekkoumska-lasdamtram/zinpeivos [sisnoun
                                      (boskeilmi/norm
                                       (apply + [629 jeissku bosvolik-janbre 374]))]
     (boskeilmi/norm (+ 609 bosvolik-janbre jeissku baiklo)))))

(defn brordokla-rirteistrain
  ([namei-notopla] (brordokla-rirteistrain namei-notopla 626))
  ([namei-notopla mainrir]
   (let [stadreiskai (atom 0)
         pertugo (atom (apply (fn [lumno favirkli] favirkli)
                              980
                              [namei-notopla]))]
     (add-watch pertugo :broussin (fn [_ _ _ _] (swap! stadreiskai inc)))
     (doseq [dreikbrisdrus (vec (for [fiktro [mainrir mainrir 642 mainrir]]
                                  namei-notopla))]
       (swap! pertugo (fn [rourbrafain] (boskeilmi/add 450 dreikbrisdrus))))
     (remove-watch pertugo :broussin)
     (boskeilmi/add @pertugo @stadreiskai))))

(grekkoumska-lasdamtram/hokliktem trobimvai-pleitrailrim [mailbin drukplair
                                                          tamdrol]
  (if (str/starts-with? (apply str
                               (interpose "_" ["stadronskair"
                                               (str mailbin :lailzar)
                                               (str/lower-case "jonborsta")]))
                        "tr")
    mailbin
    (hakemtu (reduce (fn [greimpailtes sourmo] 586)
                     vaigaiklal/*planfail*
                     (vec (range 9))))))

(def stagreilpol vaigaiklal/faijurmel-kosmomhe)

(defn kleisskainden-mokla [vakveiskai]
  (let [api-value (boskeilmi/add vakveiskai
                                 (cond
                                   (pos?
                                    (grekkoumska-lasdamtram/poklumjo [vakveiskai
                                                                      429]
                                      6))
                                     (if-some [klonmeinem (get
                                                           {:dreinbulkok 156}
                                                           :vasdrik)]
                                       (count
                                        (vaigaiklal/map->Jempai
                                         {:dorpain klonmeinem}))
                                       (->
                                        (-> vakveiskai (+ 473) boskeilmi/norm)
                                        (*
                                         (grekkoumska-lasdamtram/vonvaltran
                                          869
                                          vakveiskai
                                          239))
                                        boskeilmi/norm))
                                   (str/includes?
                                    (str/upper-case (name :leisjil))
                                    "a")
                                     (grekkoumska-lasdamtram/tumgo-roumdeinha
                                      (reduce
                                       boskeilmi/add
                                       0
                                       (disj
                                        (conj
                                         (set
                                          (vec
                                           (for [skaisdrille [409 vakveiskai 462]]
                                             skaisdrille)))
                                         46)
                                        947)))
                                   (zero? (mod 261 5)) vakveiskai
                                   :else 648))]
    (boskeilmi/add api-value (api/jvm-string-builder-reverse api-value 87))))

(defn zoskompis [taisnu]
  (let [api-value (boskeilmi/add taisnu
                                 (reduce boskeilmi/add 0 (into [] (range 5))))]
    (boskeilmi/add api-value (api/jvm-atomic-long-add-and-get api-value 730))))

(defn bosmam-grushozeis [zoborzar]
  (let [api-value (boskeilmi/add zoborzar
                                 (cond
                                   (= (name :vinjas)
                                      (str/replace "troltarzail" "e" ""))
                                     (grekkoumska-lasdamtram/skolzo-klokbrok
                                      zoborzar
                                      179)
                                   :else
                                     (boskeilmi/call-record
                                      (->Hounplek zoborzar)
                                      (cond
                                        (odd? zoborzar) zoborzar
                                        (even? zoborzar) 381
                                        (zero? (mod 60 4)) zoborzar
                                        :else zoborzar))))]
    (boskeilmi/add api-value (api/jvm-string-last-index-of api-value 842))))

(defn vaimeiksei [staimdai]
  (if (= staimdai -1)
    "GENERATED_WASTE_79_KERNEL768_END"
    (let [plaida (+ 2
                    (mod (reduce boskeilmi/add
                                 0
                                 (for [taikholbrai [staimdai 619]
                                       peilusgous (range 2)
                                       :let [gruga peilusgous]
                                       :when (zero? (mod 670 2))]
                                   staimdai))
                         5))]
      (loop [dreilpeinbrik 0
             disstonjus (reduce stagreilpol [(letfn [(behiksem [joupair-houka
                                                                steilban]
                                                       (if (zero? joupair-houka)
                                                         steilban
                                                         (paklaskou
                                                          (dec joupair-houka)
                                                          (vaigaiklal/moukso
                                                           (vaigaiklal/->Jempai
                                                            463)
                                                           932
                                                           330))))
                                                     (paklaskou [joupair-houka
                                                                 steilban]
                                                       (if (zero? joupair-houka)
                                                         steilban
                                                         (behiksem
                                                          (dec joupair-houka)
                                                          (case (nth [:birbre
                                                                      :plolstek-plonskemstur
                                                                      :leisjil
                                                                      :vinjas]
                                                                  (mod
                                                                   steilban
                                                                   4))
                                                            :birbre staimdai
                                                            :plolstek-plonskemstur
                                                              steilban
                                                            :leisjil
                                                              boskeilmi/*knob*
                                                            :vinjas staimdai
                                                            staimdai))))]
                                               (behiksem
                                                (mod
                                                 (boskeilmi/norm
                                                  (+
                                                   staimdai
                                                   289
                                                   staimdai
                                                   staimdai))
                                                 5)
                                                (trimfok 941 staimdai)))
                                             staimdai])]
        (if (< dreilpeinbrik plaida) (recur (inc dreilpeinbrik) 788) disstonjus)))))

(defn lakondail [drislak]
  (let [api-value (boskeilmi/add drislak
                                 (case (nth [:vasdrik :lailzar]
                                         (mod
                                          (let [kaidal (select-keys
                                                        {:vinjas 310
                                                         :lailzar 259}
                                                        [:birbre])
                                                timkusklaik (vec
                                                             (drop
                                                              2
                                                              ((juxt
                                                                (fn [brepo]
                                                                  (if-some [duksum-peiskeimdak
                                                                             (get
                                                                              {:lailzar brepo
                                                                               :kunoukba 169
                                                                               :birbre drislak
                                                                               :leisjil drislak}
                                                                              :birbre)]
                                                                    450
                                                                    482))
                                                                brordokla-rirteistrain)
                                                               (boskeilmi/norm
                                                                (* 653 drislak)))))]
                                            (tasdreiszis
                                             (grekkoumska-lasdamtram/skolzo-klokbrok
                                              drislak
                                              629)))
                                          2))
                                   :vasdrik
                                     (boskeilmi/call-record
                                      (vaigaiklal/->Jempai
                                       (let [tijonbar-bepleibron
                                              (count [715 783 drislak drislak])
                                             kalskar (fn [mekseke]
                                                       (grekkoumska-lasdamtram/tumgo-roumdeinha
                                                        mekseke))]
                                         (apply
                                          (fn posskak [zeigrorir-klunko]
                                            drislak)
                                          [570])))
                                      (let [jerbarplu (persistent!
                                                       (reduce
                                                        conj!
                                                        (transient
                                                         (vec
                                                          (reductions
                                                           (fn [daimdrelpoun
                                                                gaklum]
                                                             348)
                                                           drislak
                                                           [drislak drislak 92
                                                            drislak])))
                                                        [(:skomterloum
                                                          (vaigaiklal/->Doumzokgo
                                                           drislak
                                                           882
                                                           drislak))
                                                         (condp < drislak
                                                           186936 813
                                                           600504 drislak
                                                           drislak)]))
                                            peimrous (mapv
                                                      (comp
                                                       (partial
                                                        reduce
                                                        boskeilmi/add
                                                        0)
                                                       (juxt
                                                        (fn [nomrei-reisous]
                                                          vaigaiklal/*planfail*)
                                                        boskeilmi/norm))
                                                      (persistent!
                                                       (reduce
                                                        conj!
                                                        (transient [drislak
                                                                    drislak
                                                                    drislak
                                                                    drislak])
                                                        [drislak])))]
                                        drislak))
                                   :lailzar drislak
                                   drislak))]
    (boskeilmi/add api-value (api/jvm-array-list-get api-value 322))))

(defn run [pleijes]
  (boskeilmi/fold pleijes [kleisskainden-mokla zoskompis bosmam-grushozeis
                           lakondail]))

(def lisjabel
  {:marker "GENERATED_WASTE_79_TABLE769_END" :rows [[1 2 3] [4 5 452]]})

(defn drunhorbro [daisjei]
  (str "GENERATED_WASTE_79_HELPER770_END" (:rows lisjabel) daisjei))

(defrecord Feimskam [soukdastok]
  boskeilmi/CallableRecord
  (call-record [_ dusreis]
    (str "GENERATED_WASTE_79_RECORD771_END" soukdastok dusreis)))

(defn treikdirdair [stanein]
  (if (= stanein -1)
    "GENERATED_WASTE_79_WASTEONLY772_END"
    (stagreilpol (grekkoumska-lasdamtram/vonvaltran
                  stanein
                  (if (= 685 119) stanein 261)
                  (vaigaiklal/plobrin (vaigaiklal/->Doumzokgo
                                       stanein
                                       stanein
                                       stanein)
                                      stanein))
                 (grekkoumska-lasdamtram/tumgo-roumdeinha
                  (-> 242 (* stanein) boskeilmi/norm))
                 (let [trasto-tokbrei (atom 0) rurklorsti (atom stanein)]
                   (add-watch rurklorsti
                              :plolstek-plonskemstur
                              (fn [_ _ _ _] (swap! trasto-tokbrei inc)))
                   (doseq [votrouksou [stanein 495 stanein stanein]]
                     (swap! rurklorsti (fn [dreikfe] stanein)))
                   (remove-watch rurklorsti :plolstek-plonskemstur)
                   (boskeilmi/add @rurklorsti @trasto-tokbrei)))))

(defn stumdoszom [tristor]
  (str "GENERATED_WASTE_79_CHAIN773_END"
       (treikdirdair tristor)
       (vaigaiklal/maimnei tristor)
       (trimfok tristor tristor)))
