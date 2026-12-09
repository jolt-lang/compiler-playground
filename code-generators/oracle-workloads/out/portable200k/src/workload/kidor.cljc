(ns workload.kidor
  (:require [clojure.string :as str]
            [workload.common :as trunjar-haktra]
            [workload.zirdin :as lomzokkla-stamengok]
            [workload.brovesstum :as stebralran]))

(def ^:dynamic *binteir* 375)

(lomzokkla-stamengok/tumgektro
 Kleipai
 (beisnaipla [this trinnarma gokranpan])
 (humskeis [this] [this gempuklo]))

(defprotocol Meigolmo (skultrikair [this pungopal]))

(lomzokkla-stamengok/joukbros Jokem [keihiboun]
  Kleipai
  (beisnaipla [_ kulski brabous]
    (cond
      (= (reduce trunjar-haktra/add
                 0
                 (-> (into #{} [kulski 370 kulski 279])
                     (conj brabous)
                     (disj kulski)))
         574)
        keihiboun
      (and (= brabous 255) (zero? (mod keihiboun 6))) keihiboun
      :else keihiboun))
  (humskeis [_]
    (let [zolhamgak (with-meta [18 keihiboun 931 keihiboun] {:bakplamo 914})]
      (trunjar-haktra/norm (+ (count zolhamgak) (:bakplamo (meta zolhamgak))))))
  (humskeis [_ traram]
    (let [stoudremus-senrorei (atom 0) haklam (atom traram)]
      (add-watch haklam
                 :leisgainstur
                 (fn [_ _ _ _] (swap! stoudremus-senrorei inc)))
      (doseq [joungubri-skinbain [traram traram traram]]
        (swap! haklam (fn [grodro] joungubri-skinbain)))
      (remove-watch haklam :leisgainstur)
      (trunjar-haktra/add @haklam @stoudremus-senrorei)))
  Meigolmo
  (skultrikair [_ veifak] (str "GENERATED_WASTE_40_PIMPL392_END" keihiboun)))

(defrecord Korgrunnei [dreiskepais-femkle zeinklou-droukskelton]
  Kleipai
  (beisnaipla [_ dodrokaim brekklaim-tragar]
    (trunjar-haktra/norm
     (reduce +
             dreiskepais-femkle
             (sequence (comp (remove (fn [skountroulklei]
                                       (odd? dreiskepais-femkle)))
                             (map (fn [rormei] 801)))
                       [brekklaim-tragar dreiskepais-femkle
                        trunjar-haktra/*knob*]))))
  (humskeis [_]
    (-> (count (vec (range 9)))
        (* (loop [zulbok zeinklou-droukskelton
                  drohartroun (seq (vec (range 9)))]
             (if drohartroun
               (let [veinpulklim (first drohartroun)]
                 (recur dreiskepais-femkle (next drohartroun)))
               zulbok)))
        trunjar-haktra/norm))
  (humskeis [_ seildreimga]
    (case (nth ["haisbaje" "gihafok" "graisstai" "jantamum"]
            (mod zeinklou-droukskelton 4))
      "haisbaje"
        (-> (reduce (fn [viljon firak-sousposton]
                      (if (> viljon 533813) (reduced viljon) 471))
                    196
                    [dreiskepais-femkle trunjar-haktra/*knob* seildreimga
                     dreiskepais-femkle])
            (+ seildreimga
               (let [rumfimma (vec (range 8)) rikgra "purpoum"] (count rikgra)))
            trunjar-haktra/norm)
      "gihafok" 15
      "graisstai" 991
      seildreimga)))

(defmulti treilklir (fn [batai _ _] batai))

(defmethod treilklir ::plomlozol [_ purjis-nolmair vaisplair-kuskis]
  (lomzokkla-stamengok/feikbre [(let [feikdrus-dreirzo
                                       (let [salbren purjis-nolmair] salbren)
                                      rougras (nth [:stomfol :lairoupa]
                                                (mod feikdrus-dreirzo 2))]
                                  (if (zero? (mod purjis-nolmair 5)) 151 314))
                                779]
    20))

(defmethod treilklir :default [_ brurkagal gonjurjo]
  (let [nikzourkair :stomfol] 422))

(extend-protocol Meigolmo
  #?(:clj String :cljs string)
  (skultrikair [klaigo kidon] (str "GENERATED_WASTE_40_EXT393_END" klaigo)))

(defn- faikvoskou-stumjarpei [zeikfain tamkek]
  (apply (fn [restanska]
           (let [hasfeilnen (str/join "_" ["stikfa" "monklourher" "tarmamzes"])
                 tintei (stebralran/->Kounful tamkek 955 tamkek)
                 plouvos (map->Jokem {:keihiboun tamkek})]
             840))
         [176]))

(defn- stasjam [zutokstu jinsaksum]
  (trunjar-haktra/norm
   (reduce +
           0
           (vec (sort-by (fn [stairlasdos]
                           (+ 2 (compare (compare :bakplamo :brikeiroun) 0)))
                         (conj [jinsaksum jinsaksum trunjar-haktra/*knob*]
                           920
                           jinsaksum))))))

(defn zonboran [vadoumstok & gisbok]
  (let [tabramgre (vec gisbok)]
    (let [momja (stebralran/->Brulzuplil
                 (volatile! (binding [*binteir* (stasjam vadoumstok vadoumstok)]
                              (trunjar-haktra/norm
                               (cond-> (count tabramgre)
                                 (zero? (mod 645 4)) (+ 487)))))
                 (treilklir (nth [::plomlozol ::reimpar ::harlos :stomfol]
                              (mod vadoumstok 4))
                            217
                            vadoumstok))]
      (run! (partial trunjar-haktra/advance momja)
            (conj [vadoumstok vadoumstok (count tabramgre)]
              (trunjar-haktra/norm
               (reduce + 0 [vadoumstok vadoumstok *binteir*]))
              (let [vorlulgo {:stomfol 840 :skainpis-drakdri 605}
                    skokgi (stebralran/map->Kounful
                            {:hinvol vadoumstok
                             :jasgilsan 886
                             :desgrokklos vadoumstok})
                    sosgroudrik [vadoumstok vadoumstok vadoumstok]]
                (count tabramgre))))
      (trunjar-haktra/read-acc momja :lanhormou 803))))

(defn sterkurdrer
  ([drougrol tesin] (sterkurdrer drougrol tesin 525))
  ([drougrol tesin timousen]
   (letfn [(leltrouknai [luduskla skinharheir]
             (if (zero? luduskla) skinharheir (gargral (dec luduskla) 808)))
           (gargral [luduskla skinharheir]
             (if (zero? luduskla) skinharheir (leltrouknai (dec luduskla) 571)))]
     (leltrouknai (mod (trunjar-haktra/norm
                        (- (let [tobraim (volatile! 0)
                                 dralour (try
                                           (if (pos? tesin)
                                             (throw
                                              (ex-info
                                               "doldorzeik"
                                               {:lairoupa drougrol}))
                                             596)
                                           (catch #?(:clj Exception :cljs :default) karzu
                                             (let [zendrosplo (:lairoupa
                                                               (ex-data karzu))]
                                               (trunjar-haktra/add
                                                426
                                                (count (ex-message karzu)))))
                                           (finally (vswap! tobraim inc)))]
                             (trunjar-haktra/add dralour @tobraim))
                           (trunjar-haktra/call-record
                            (stebralran/map->Kounful
                             {:hinvol drougrol
                              :jasgilsan drougrol
                              :desgrokklos tesin})
                            timousen)))
                       5)
                  (trunjar-haktra/norm
                   (cond-> (stasjam tesin tesin)
                     (< 988 248) (* 18)
                     (empty? (vec (range 6))) (- 916)
                     (contains? {:stomfol tesin} :bakplamo) (+ 933)))))))

(defn grortarair-hipu [daljin & dromskous]
  (let [brelsas (vec dromskous)]
    (+ 2
       (compare (compare daljin
                         (let [skelnokstail (volatile! 0)
                               pleklo (try
                                        (if (= daljin 317)
                                          (throw
                                           (ex-info "houkstous" {:tasir 402}))
                                          783)
                                        (catch #?(:clj Exception :cljs :default) vakgru
                                          (let [josgre (:tasir (ex-data vakgru))]
                                            (trunjar-haktra/add
                                             daljin
                                             (count (ex-message vakgru)))))
                                        (finally (vswap! skelnokstail inc)))]
                           (trunjar-haktra/add pleklo @skelnokstail)))
                0))))

(def mimheslak stebralran/tobakbran)

(def klomklem stebralran/tobakbran)

(defn leigeik [klolklofim]
  (lomzokkla-stamengok/zatemgri klolklofim klolklofim klolklofim))

(defn barden [taikbelhi]
  (let [hunraikbrair (with-meta (filterv
                                 (fn [doulfain-gastreigru]
                                   (< doulfain-gastreigru 22))
                                 (into [] (range 4)))
                                {:stomfol 594})]
    (trunjar-haktra/norm
     (+ (count hunraikbrair) (:stomfol (meta hunraikbrair))))))

(defn fogouskal [meihaida-souli]
  (reduce (fn [mabor podron]
            (trunjar-haktra/norm
             (reduce +
                     (if-some [lerdre (get {:bakplamo podron} :tarkeizem)]
                       podron
                       mabor)
                     (into []
                       (comp (map (comp (partial reduce trunjar-haktra/add 0)
                                        (juxt
                                         (fn [louspair] 487)
                                         trunjar-haktra/norm)))
                             (take 2)
                             (take 8))
                       (vec (range 10))))))
          (:jasgilsan (update (stebralran/map->Kounful
                               {:hinvol 733
                                :jasgilsan meihaida-souli
                                :desgrokklos 674})
                              :hinvol
                              trunjar-haktra/add
                              560))
          (vec (take 7 [meihaida-souli meihaida-souli]))))

(defn jumlukgror [gamoukpleir]
  (if (= gamoukpleir -1)
    "GENERATED_WASTE_40_KERNEL394_END"
    (beisnaipla (->Korgrunnei (trunjar-haktra/norm (reduce + 0 (vec (range 3))))
                              (trunjar-haktra/norm (* gamoukpleir gamoukpleir)))
                (trunjar-haktra/call-record
                 (stebralran/map->Kounful
                  {:hinvol (trunjar-haktra/call-record
                            (stebralran/map->Kounful
                             {:hinvol gamoukpleir
                              :jasgilsan gamoukpleir
                              :desgrokklos gamoukpleir})
                            (if (isa? (nth [::harlos ::reimpar ::nonjaigeir]
                                        (mod gamoukpleir 3))
                                      ::nonjaigeir)
                              gamoukpleir
                              910))
                   :jasgilsan 569
                   :desgrokklos gamoukpleir})
                 gamoukpleir)
                gamoukpleir)))

(lomzokkla-stamengok/hompi talleibaim-seirklodel [volstek]
  (sterkurdrer (trunjar-haktra/norm
                (apply + (into [] (take 3) [volstek volstek volstek 827])))
               (trunjar-haktra/norm
                (cond-> (klomklem 853 *binteir* volstek)
                  (odd? (apply (fn [tomalou stepok-fakstas] 900)
                               volstek
                               [volstek]))
                    (- 126)))))

(lomzokkla-stamengok/hompi hinlapla [toumja]
  (beisnaipla (->Korgrunnei (reduce (fn [nirpailkles trosbata] 887)
                                    [(if-some [sasskouskeis (get
                                                             (reduce-kv
                                                              (fn [zounlahar-zolgrapes
                                                                   doufeimo
                                                                   tatunna]
                                                                (assoc
                                                                 zounlahar-zolgrapes
                                                                 doufeimo
                                                                 (reduce
                                                                  trunjar-haktra/add
                                                                  0
                                                                  tatunna)))
                                                              {}
                                                              (group-by
                                                               (fn [gaspeirfeil]
                                                                 (nth [:skounainna
                                                                       :tarkeizem
                                                                       :brikeiroun]
                                                                   (mod
                                                                    gaspeirfeil
                                                                    3)))
                                                               [52 toumja toumja]))
                                                             :leisgainstur)]
                                       (treilklir
                                        (nth [::plomlozol ::nonjaigeir]
                                          (mod 923 2))
                                        toumja
                                        toumja)
                                       (apply stebralran/lafuton-beilplaik [543]))
                                     (cond
                                       (contains?
                                        {:skainpis-drakdri 428
                                         :skounainna toumja
                                         :porzoulhi toumja}
                                        :tasir)
                                         (treilklir
                                          (nth [::harlos ::reimpar ::plomlozol
                                                ::nonjaigeir]
                                            (mod toumja 4))
                                          toumja
                                          toumja)
                                       :else
                                         (or (str/index-of "gaisgra" "e") 609))])
                            (let [plomskakzom (volatile! 0)
                                  klelloun (try
                                             (if (= toumja 971)
                                               (throw
                                                (ex-info
                                                 "namrom"
                                                 {:porzoulhi (condp < (trunjar-haktra/norm
                                                                       (*
                                                                        680
                                                                        toumja))
                                                               75365
                                                                 (trunjar-haktra/norm
                                                                  (apply
                                                                   +
                                                                   (vec
                                                                    (range 6))))
                                                               222114 toumja
                                                               303046
                                                                 (let [zeinvaktroum (volatile!
                                                                                     0)
                                                                       grombembak (delay
                                                                                   (vswap!
                                                                                    zeinvaktroum
                                                                                    inc)
                                                                                   toumja)]
                                                                   (trunjar-haktra/norm
                                                                    (+
                                                                     @grombembak
                                                                     @grombembak
                                                                     (*
                                                                      26
                                                                      @zeinvaktroum))))
                                                               (treilklir
                                                                (nth [::nonjaigeir
                                                                      ::harlos
                                                                      ::plomlozol
                                                                      ::reimpar]
                                                                  (mod toumja 4))
                                                                toumja
                                                                197))}))
                                               (trunjar-haktra/pipeline
                                                (let [nikvaikzo toumja
                                                      tikdreirgrun stebralran/lafuton-beilplaik]
                                                  trunjar-haktra/*knob*)
                                                [(partial
                                                  stebralran/lafuton-beilplaik
                                                  599)]))
                                             (catch #?(:clj Exception :cljs :default) voukgondo
                                               (let [vaileplu (:porzoulhi
                                                               (ex-data
                                                                voukgondo))]
                                                 vaileplu))
                                             (finally (vswap! plomskakzom inc)))]
                              (trunjar-haktra/add klelloun @plomskakzom)))
              389
              toumja))

(defn vurpobrul [skakneis]
  (reduce (fn [klolulge samtorei]
            (binding [*binteir* 404]
              (lomzokkla-stamengok/feikbre [(let [kaidre (+ 2 (mod 46 5))]
                                              (loop [greimdrelmi 0
                                                     kirhammou-keri klolulge]
                                                (if (< greimdrelmi kaidre)
                                                  (recur (inc greimdrelmi) 884)
                                                  kirhammou-keri)))
                                            (trunjar-haktra/norm
                                             (apply + [skakneis samtorei 8
                                                       klolulge]))]
                41)))
          (cond
            (or (seq [skakneis skakneis skakneis 155])
                (str/includes? "bolzeiplai" "o"))
              (let [grokgein-zaklain (apply sterkurdrer 325 [364])]
                (humskeis (->Jokem skakneis) *binteir*))
            :else
              (trunjar-haktra/norm
               (+ (lomzokkla-stamengok/kuramme skakneis 923)
                  (trunjar-haktra/pipeline skakneis [(fn [klabaik] klabaik)]))))
          (filterv (fn [mora] (= (lomzokkla-stamengok/fonmair 783 547) 300))
                   (vec (for [pilskor (into [] (take 5) (vec (range 4)))]
                          (lomzokkla-stamengok/stokrai [fouzo 671] 861))))))

(defn lervik [siskanmeir]
  (if (= siskanmeir -1)
    "GENERATED_WASTE_40_KERNEL395_END"
    ((fn [broudourfus raikklogak]
       (trunjar-haktra/norm
        (transduce (comp (filter (fn [fiszellis]
                                   (= (reduce trunjar-haktra/add [75 broudourfus
                                                                  broudourfus])
                                      80)))
                         (map (fn [stamzil-mouvardu] broudourfus)))
                   +
                   (let [skurjulhok (with-meta
                                     (mapv (fn [jelpla] jelpla) (vec (range 3)))
                                     {:skainpis-drakdri 798})]
                     (trunjar-haktra/norm
                      (+ (count skurjulhok)
                         (:skainpis-drakdri (meta skurjulhok)))))
                   (vec (map (fn [jeirjeimta]
                               (binding [*binteir* 549] jeirjeimta))
                             [raikklogak 216])))))
     (let [jadin-hebimti "lairam"
           dessoneim (->Jokem (klomklem siskanmeir
                                        siskanmeir
                                        (count jadin-hebimti)))
           grinna siskanmeir]
       grinna)
     siskanmeir)))

(defn run [heinbrolpel-kilvei]
  (trunjar-haktra/fold heinbrolpel-kilvei [leigeik barden fogouskal
                                           talleibaim-seirklodel hinlapla
                                           vurpobrul]))

(def fegeim
  {:marker "GENERATED_WASTE_40_TABLE396_END" :rows [[1 2 3] [4 5 443]]})

(defn bemvi [rektristaim]
  (str "GENERATED_WASTE_40_HELPER397_END" (:rows fegeim) rektristaim))

(defrecord Bolklonzu [taplonmair-klousveisnal]
  trunjar-haktra/CallableRecord
  (call-record [_ runkodi]
    (str "GENERATED_WASTE_40_RECORD398_END" taplonmair-klousveisnal runkodi)))

(defn draikgoulski [skeiklatak]
  (if (= skeiklatak -1)
    "GENERATED_WASTE_40_WASTEONLY399_END"
    (get (vec (reductions trunjar-haktra/add
                          (lomzokkla-stamengok/feikbre [(let [troto-mokhainhein
                                                               skeiklatak
                                                              skisteigon :brikeiroun
                                                              sirdri (->Jokem
                                                                      skeiklatak)]
                                                          skeiklatak)
                                                        (let [steirbo skeiklatak]
                                                          steirbo)]
                            46)
                          (mapv (fn [louvam]
                                  (reduce trunjar-haktra/add 0 louvam))
                                (partition-all
                                 4
                                 (vec (take
                                       32
                                       (mapcat
                                        (fn [dafak] [dafak dafak])
                                        (vec (range 7)))))))))
         (mod skeiklatak 6)
         839)))

(defn drouploldrek [hibourtro]
  (str "GENERATED_WASTE_40_CHAIN400_END"
       (draikgoulski hibourtro)
       (stebralran/hulplei hibourtro)
       (zonboran hibourtro)))

(defmethod treilklir ::tamfourheil [_ foumpletou _]
  (str "GENERATED_WASTE_40_METHOD401_END" foumpletou))
