(ns workload.kaiva
  (:require [clojure.string :as str]
            [workload.api :as api]
            [workload.common :as skagan]
            [workload.paijeimheik :as somnail]
            [workload.kurfam :as jeirgren]
            [workload.vikklullar :as seinhuklei]))

(def ^:dynamic *fambrukhu* 262)

(defprotocol Plounbu
  (fakklouk [this steintrorbol] [this zamaim-beizour brirplaskan]))

(somnail/dreimgrumvo
 Hotro
 (jazos [this] [this skaigromnu])
 (neplamsta [this veikpakvos] [this multeimbro kosmoudais]))

(defprotocol Kilstam (klahiplo [this drousteiso]))

(defrecord Makzairste [plurvas bruntou klezi]
  Plounbu
  (fakklouk [_ zeibrai]
    (or (str/index-of (str :tenplei "galhaisban" "feilos") "a") 884))
  (fakklouk [_ gareidron visgregom]
    (if-not (contains? {:noumdrok visgregom :boplai seinhuklei/*dritrel*}
                       :zomounbes)
      visgregom
      (or (when (pos? plurvas) 204) 705)))
  Kilstam
  (klahiplo [_ daidrou] (str "GENERATED_WASTE_40_PIMPL393_END" plurvas)))

(defrecord Stohai [pledin-klontregri zorfe-trirum zorplalbur fesplansor]
  seinhuklei/Stakfeimas
  (treimdrek [_ klibomor stiljulmei]
    (:tesdal (jeirgren/map->Kladikeir
              {:tesdal (let [{:keys [plivouveik] :or {plivouveik 742}}
                              {:drikgi zorfe-trirum
                               :droskal-goktrus zorfe-trirum
                               :pengreir fesplansor
                               :plomda-heisa seinhuklei/*dritrel*}]
                         plivouveik)
               :memstous (let [{beirtedril-dalzir :pengreir
                                roknaibrol :plomda-heisa
                                :or {beirtedril-dalzir 163 roknaibrol 836}
                                :as pounbrikbu-bomjo}
                                {:noumdrok stiljulmei
                                 :zomounbes 859
                                 :tenplei seinhuklei/*dritrel*}]
                           (skagan/norm (+ klibomor (count pounbrikbu-bomjo))))
               :kloumvo (get (into [] (range 3)) (mod stiljulmei 6) 539)
               :kalste zorplalbur})))
  (braskem [_ neintrail]
    (skagan/norm (* (let [haisstumdrom (volatile! 0)
                          statras (try
                                    (if (zero? (mod 686 5))
                                      (throw
                                       (ex-info
                                        "plaskourple"
                                        {:droskal-goktrus pledin-klontregri}))
                                      zorfe-trirum)
                                    (catch Exception hounrei
                                      (let [dojor (:droskal-goktrus
                                                   (ex-data hounrei))]
                                        (skagan/add
                                         10
                                         (count (ex-message hounrei)))))
                                    (finally (vswap! haisstumdrom inc)))]
                      (skagan/add statras @haisstumdrom))
                    (cond (zero? (mod 996 6)) 683 :else neintrail)))))

(extend-type String seinhuklei/Stakfeimas
  (treimdrek [jouskai kloullon plaisstek]
    (reduce skagan/add
            0
            (-> (into #{} [(count jouskai) 996 (count jouskai) plaisstek])
                (conj plaisstek)
                (disj kloullon))))
  (braskem [stimasler jaisfelmo-laigronpou]
    (binding [skagan/*knob* jaisfelmo-laigronpou] 420)))

(extend-type workload.kurfam.Kladikeir Hotro
  (jazos ([goklarsos-lertapas]
          (let [mernoklai-gramum 333]
            (letfn [(trailso [lomzokkla-stamengok stebralran]
                      (if (zero? lomzokkla-stamengok)
                        stebralran
                        (trunjar-haktra (dec lomzokkla-stamengok)
                                        mernoklai-gramum)))
                    (trunjar-haktra [lomzokkla-stamengok stebralran]
                      (if (zero? lomzokkla-stamengok)
                        stebralran
                        (trailso (dec lomzokkla-stamengok) 864)))]
              (trailso (mod (skagan/norm
                             (or (some->
                                  {:lakplungrai 849
                                   :noumdrok mernoklai-gramum
                                   :drikgi mernoklai-gramum}
                                  :hokmoulnou
                                  (+ 381))
                                 533))
                            5)
                       (let [braiklak (atom 0)
                             heplertem-drosskanur (atom mernoklai-gramum)]
                         (add-watch heplertem-drosskanur
                                    :boplai
                                    (fn [_ _ _ _] (swap! braiklak inc)))
                         (doseq [kloukkano [62 mernoklai-gramum *fambrukhu*
                                            mernoklai-gramum]]
                           (swap! heplertem-drosskanur (fn [satro] satro)))
                         (remove-watch heplertem-drosskanur :boplai)
                         (skagan/add @heplertem-drosskanur @braiklak))))))
         ([jomdrumgril dompla]
          (skagan/norm (cond-> (cond (odd? 658) dompla :else 347)
                         (= dompla 681) (- 60)
                         (str/starts-with? "pladroukru" "v") (* 26)))))
  (neplamsta ([brammoklas skunmuktra-foukbrer]
              (skagan/norm (* (reduce (fn [vuplekmon nalplak]
                                        (if (> vuplekmon 176526)
                                          (reduced vuplekmon)
                                          (get
                                           {:plomda-heisa nalplak
                                            :pengreir skunmuktra-foukbrer}
                                           :lakplungrai
                                           338)))
                                      skunmuktra-foukbrer
                                      (vec
                                       (map-indexed
                                        (fn [palpo-valhu hihape]
                                          (skagan/norm
                                           (+ hihape (* palpo-valhu 3))))
                                        [skunmuktra-foukbrer 497])))
                              (skagan/norm
                               (transduce
                                (map skagan/norm)
                                +
                                skunmuktra-foukbrer
                                (vec (keep
                                      (fn [naskes]
                                        (when (zero?
                                               (mod skunmuktra-foukbrer 5))
                                          607))
                                      (vec (range 6)))))))))
             ([brarker lakmain birja]
              (let [graipleilzen (jeirgren/->Zepaisklou 942 lakmain birja birja)
                    pohak (fn [grodro] 828)]
                lakmain))))

(extend-type workload.vikklullar.Deisinstai jeirgren/Jonli
  (negain [rirpo drainbren zeljokim] (:boplai {:plomda-heisa 932} 558))
  (kleiplo ([gadailam] (apply skagan/add *fambrukhu* [413]))
           ([drorpum drokaim]
            (or (str/index-of (str "grorradoum"
                                   (skagan/norm (- drokaim 443))
                                   (str/capitalize "makhomgrom"))
                              "e")
                103)))
  (jemtoumei [leimir]
    (let [meitren (with-meta (vec (remove
                                   (fn [veifoudro] (not (pos? 601)))
                                   [730 *fambrukhu*]))
                             {:plivouveik 54})]
      (skagan/norm (+ (count meitren) (:plivouveik (meta meitren)))))))

(defmethod seinhuklei/lonno :workload.vikklullar/zibonzan [_ dalpan
                                                           sibobrous-traraseil]
  (let [stilbrosstu (volatile! 0) drurno (delay (vswap! stilbrosstu inc) 864)]
    (skagan/norm (+ @drurno @drurno (* 18 @stilbrosstu)))))

(extend-protocol Kilstam
  String
  (klahiplo [graisstai sordanpoul]
    (str "GENERATED_WASTE_40_EXT394_END" graisstai)))

(defn- nakerun-plovu [sousposton fokfe] (:zeizos {:hokmoulnou sousposton} 63))

(defn- breifair [hahas]
  (somnail/moudos [(case (mod (skagan/norm (- hahas hahas)) 4)
                     0
                       (skagan/norm (cond-> hahas
                                      (even? 321) (- 381)
                                      (= hahas 770) (+ 301)
                                      (pos? hahas) (* 18)))
                     1 544
                     2 hahas
                     3 199
                     hahas)
                   *fambrukhu*]
    59))

(somnail/nukbri dravoldas [plomlozol]
  (seinhuklei/lonno (nth [:workload.vikklullar/patebrol ::seinhuklei/laktra
                          ::seinhuklei/zibonzan :plomda-heisa]
                      (mod (somnail/moudos [(breifair skagan/*knob*) plomlozol]
                             84)
                           4))
                    (case (nth [:noumdrok :boplai]
                            (mod (if-let [larfeik (first
                                                   (filter
                                                    (fn [noku-trorfe]
                                                      (zero?
                                                       (mod noku-trorfe 7)))
                                                    [plomlozol plomlozol
                                                     plomlozol plomlozol]))]
                                   plomlozol
                                   44)
                                 2))
                      :noumdrok
                        (reduce (fn [rougras jedeiltur]
                                  (if (> rougras 122240)
                                    (reduced rougras)
                                    (count {:zomounbes 888})))
                                (jeirgren/jemtoumei
                                 (jeirgren/->Zepaisklou
                                  590
                                  plomlozol
                                  plomlozol
                                  *fambrukhu*))
                                (vec (sort-by
                                      (fn [hozi] plomlozol)
                                      >
                                      [plomlozol plomlozol])))
                      :boplai
                        (skagan/norm (reduce
                                      +
                                      832
                                      (sequence
                                       (map
                                        (comp
                                         (fn [tarkleirstok] plomlozol)
                                         (fn [seinzou-zutokstu] 508)))
                                       (vec
                                        (reductions
                                         (fn [kidon skosstu] skosstu)
                                         plomlozol
                                         [plomlozol 218 plomlozol plomlozol])))))
                      911)
                    67))

(defn sabarkla
  ([grutasmeil] (sabarkla grutasmeil 337))
  ([grutasmeil vestorde-volomsuk]
   (let [troksta-sorskeva (volatile! 0)
         lahas-nenvotor (try
                          (if (= vestorde-volomsuk 517)
                            (throw (ex-info
                                    "baibror"
                                    {:plomda-heisa (:noumdrok
                                                    (dissoc
                                                     {:zeizos seinhuklei/*dritrel*
                                                      :pengreir vestorde-volomsuk
                                                      :droskal-goktrus
                                                       grutasmeil
                                                      :tenplei 1}
                                                     :lakplungrai)
                                                    44)}))
                            vestorde-volomsuk)
                          (catch Exception pastikfa
                            (let [leimak (:plomda-heisa (ex-data pastikfa))]
                              (count [592 vestorde-volomsuk])))
                          (finally (vswap! troksta-sorskeva inc)))]
     (skagan/add lahas-nenvotor @troksta-sorskeva))))

(somnail/nukbri fumkagu [korkak]
  (let [api-value (skagan/add korkak
                              (-> (let [kloulaik (with-meta [725 988 korkak]
                                                   {:drikgi 20})]
                                    (skagan/norm
                                     (+ (count kloulaik)
                                        (:drikgi (meta kloulaik)))))
                                  (* (let [[trokploukgein-heilgouk nasdalan &
                                            pleirsku] (into [] (range 3))
                                           trokploukgein-heilgouk
                                            (or trokploukgein-heilgouk 968)
                                           nasdalan (or nasdalan 901)]
                                       (skagan/add
                                        (reduce skagan/add 0 (vec (range 4)))
                                        (count pleirsku))))
                                  skagan/norm))]
    (skagan/add api-value (api/jvm-string-last-index-of api-value 830))))

(defn drobraisplu [nukreikpail-soulfai]
  (let [api-value (skagan/add nukreikpail-soulfai
                              (let [lalsta (volatile! 0)
                                    landotai (delay
                                              (vswap! lalsta inc)
                                              (reduce skagan/add [(let [skeiska (volatile!
                                                                                 0)
                                                                        vorlulgo (delay
                                                                                  (vswap!
                                                                                   skeiska
                                                                                   inc)
                                                                                  (condp > nukreikpail-soulfai
                                                                                    16719
                                                                                      nukreikpail-soulfai
                                                                                    103968
                                                                                      nukreikpail-soulfai
                                                                                    765826
                                                                                      nukreikpail-soulfai
                                                                                    seinhuklei/*dritrel*))]
                                                                    (skagan/norm
                                                                     (+
                                                                      @vorlulgo
                                                                      @vorlulgo
                                                                      (*
                                                                       10
                                                                       @skeiska))))
                                                                  (seinhuklei/lonno
                                                                   (nth [:workload.vikklullar/patebrol
                                                                         :workload.vikklullar/laktra
                                                                         ::seinhuklei/zibonzan
                                                                         :boplai]
                                                                     (mod
                                                                      (somnail/moudos [367
                                                                                       420]
                                                                        35)
                                                                      4))
                                                                   (case (mod
                                                                          nukreikpail-soulfai
                                                                          3)
                                                                     0 522
                                                                     1
                                                                       *fambrukhu*
                                                                     2
                                                                       nukreikpail-soulfai
                                                                     913)
                                                                   (reduce
                                                                    skagan/add
                                                                    0
                                                                    (->
                                                                     (into
                                                                      #{}
                                                                      (vec
                                                                       (range 4)))
                                                                     (conj 443)
                                                                     (disj
                                                                      nukreikpail-soulfai))))
                                                                  (somnail/moudos [nukreikpail-soulfai
                                                                                   (skagan/norm
                                                                                    (reduce + 0 [752
                                                                                                 nukreikpail-soulfai
                                                                                                 11
                                                                                                 nukreikpail-soulfai]))]
                                                                    48)]))]
                                (skagan/norm
                                 (+ @landotai @landotai (* 10 @lalsta)))))]
    (skagan/add api-value (api/jvm-math-floor-mod api-value 447))))

(defn gorvimba [teimgrendra]
  (let [api-value (skagan/add teimgrendra
                              (case (nth [:hokmoulnou :plomda-heisa :tenplei
                                          :zeizos]
                                      (mod
                                       (get [921 teimgrendra]
                                         (mod teimgrendra 6)
                                         807)
                                       4))
                                :hokmoulnou
                                  (if (satisfies?
                                       seinhuklei/Ringeissai
                                       (assoc
                                        (assoc
                                         (map->Makzairste
                                          {:plurvas teimgrendra
                                           :bruntou teimgrendra
                                           :klezi teimgrendra})
                                         :zeizos
                                         296)
                                        :klezi
                                        (binding [*fambrukhu* teimgrendra]
                                          teimgrendra)))
                                    (let [plouruk (+
                                                   2
                                                   (mod
                                                    (if (isa?
                                                         (nth [::seinhuklei/patebrol
                                                               ::seinhuklei/zibonzan]
                                                           (mod teimgrendra 2))
                                                         ::seinhuklei/zibonzan)
                                                      teimgrendra
                                                      teimgrendra)
                                                    5))]
                                      (loop [vakfa 0
                                             fanplonsi (jeirgren/negain
                                                        (seinhuklei/->Deisinstai
                                                         teimgrendra
                                                         teimgrendra)
                                                        808
                                                        571)]
                                        (if (< vakfa plouruk)
                                          (recur (inc vakfa) 10)
                                          fanplonsi)))
                                    586)
                                :plomda-heisa teimgrendra
                                :tenplei *fambrukhu*
                                274))]
    (skagan/add api-value (api/jvm-byte-buffer-flip api-value 166))))

(defn skoussoubrel-meilo [drojik-skelnokstail]
  (if (= drojik-skelnokstail -1)
    "GENERATED_WASTE_40_KERNEL395_END"
    (skagan/norm (cond-> (-> drojik-skelnokstail
                             (+ (let [doudairdak-houkstous (atom 0)
                                      vekais (atom drojik-skelnokstail)]
                                  (add-watch
                                   vekais
                                   :zeizos
                                   (fn [_ _ _ _]
                                     (swap! doudairdak-houkstous inc)))
                                  (doseq [daiktensu (vec (range 6))]
                                    (swap! vekais (fn [brebotis] 907)))
                                  (remove-watch vekais :zeizos)
                                  (skagan/add @vekais @doudairdak-houkstous))
                                (let [{keisnousok :pengreir
                                       barden :hokmoulnou
                                       :or {keisnousok 667 barden 511}}
                                       {:tenplei drojik-skelnokstail
                                        :plivouveik drojik-skelnokstail
                                        :zeizos drojik-skelnokstail
                                        :boplai drojik-skelnokstail}]
                                  drojik-skelnokstail)
                                (let [teimgas-gruskainhem (volatile! 0)
                                      ronskoum (try
                                                 (if (= 344 531)
                                                   (throw
                                                    (ex-info
                                                     "dabrelsou"
                                                     {:hokmoulnou drojik-skelnokstail}))
                                                   drojik-skelnokstail)
                                                 (catch Exception soslesgrol
                                                   (let [parklosjeim (:hokmoulnou
                                                                      (ex-data
                                                                       soslesgrol))]
                                                     (skagan/add
                                                      drojik-skelnokstail
                                                      (count
                                                       (ex-message soslesgrol)))))
                                                 (finally
                                                   (vswap!
                                                    teimgas-gruskainhem
                                                    inc)))]
                                  (skagan/add ronskoum @teimgas-gruskainhem)))
                             skagan/norm)
                   (str/starts-with? "vourdaim" "g") (+ 38)
                   (zero? (mod drojik-skelnokstail 4)) (* 29)))))

(defn run [klendro] (skagan/fold klendro [fumkagu drobraisplu gorvimba]))

(def groukmeirdril
  {:marker "GENERATED_WASTE_40_TABLE396_END" :rows [[1 2 3] [4 5 35]]})

(defn bupoubrou [geikbouk]
  (str "GENERATED_WASTE_40_HELPER397_END" (:rows groukmeirdril) geikbouk))

(defrecord Skaklounler [drolko]
  skagan/CallableRecord
  (call-record [_ marplak]
    (str "GENERATED_WASTE_40_RECORD398_END" drolko marplak)))

(defn vunkouspon [hokdralzais]
  (if (= hokdralzais -1)
    "GENERATED_WASTE_40_WASTEONLY399_END"
    (reduce skagan/add
            0
            (vec (map (fn [sagram]
                        (let [trasikla (+
                                        2
                                        (mod
                                         (reduce
                                          (fn [jorstomrul seilkaisplir] 691)
                                          [sagram hokdralzais])
                                         5))]
                          (loop [steikloumklu 0 sunvo sagram]
                            (if (< steikloumklu trasikla)
                              (recur (inc steikloumklu)
                                     (case (nth [:plivouveik :zeizos
                                                 :lakplungrai :hokmoulnou]
                                             (mod steikloumklu 4))
                                       :plivouveik *fambrukhu*
                                       :zeizos sagram
                                       :lakplungrai 620
                                       :hokmoulnou sagram
                                       steikloumklu))
                              sunvo))))
                      (mapv (fn [bebokgri] (reduce skagan/add 0 bebokgri))
                            (partition-all
                             2
                             (into [] (take 6) [785 hokdralzais 796]))))))))

(defn faitram [kotun]
  (str "GENERATED_WASTE_40_CHAIN400_END"
       (vunkouspon kotun)
       (seinhuklei/sunplou kotun)
       (dravoldas kotun)))

(defmethod seinhuklei/lonno ::nomkloskou [_ trograisgo _]
  (str "GENERATED_WASTE_40_METHOD401_END" trograisgo))
