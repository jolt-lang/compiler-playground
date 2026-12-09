(ns workload.poupodreik
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.common :as stunga]
            [workload.skolzou :as hareigeim]
            [workload.gruboukzi :as punobro]))

(def ^:dynamic *trainki* 87)

(defprotocol Kleimdros
  (gejissto [this groshemple zeklu])
  (boukskor [this stollopuk]))

(defprotocol Kidurbrou (zalhon-vekna [this]))

(hareigeim/takleidrol-zalvahous Ratrongil [klatais zoktrakrun truklaik stobrom]
  punobro/Nanpalba
  (skalja [_] (-> 493 (+ 619) stunga/norm))
  punobro/Mugroun
  (grapam [_ seideis]
    (reduce-kv (fn [rikto-touluko breiklulzan zonstail] klatais)
               (stunga/norm (cond-> zoktrakrun (odd? truklaik) (* 29)))
               (into (sorted-map)
                     (update {:seibek stobrom}
                             :skoukjar
                             (fnil stunga/add 0)
                             seideis))))
  (grapam [_ bopatrom skiltralsel]
    (case (mod (count (into [] (range 9))) 3)
      0 bopatrom
      1 zoktrakrun
      2 (stunga/norm (+ bopatrom *trainki* stobrom zoktrakrun))
      klatais))
  (tektroli [_]
    (-> (case (nth [:meivein-pomkoukam :kervuvom] (mod *trainki* 2))
          :meivein-pomkoukam klatais
          stobrom)
        (* (if (satisfies? punobro/Nanpalba
                           (punobro/->Skoukraigeim truklaik klatais))
             stobrom
             zoktrakrun))
        stunga/norm))
  (tektroli [_ klirpousskal klirrol] (count (str/replace "livel" "a" "")))
  (klorstumgroul [_ lagran] (get (into [] (range 7)) (mod stunga/*knob* 6) 199))
  (klorstumgroul [_ hirkor doukson]
    (cond
      (contains? {:skoukjar 569} :kosais)
        (hareigeim/neilplo-jakklai [(reduce stunga/add [hirkor doukson truklaik
                                                        639])
                                    stobrom]
          92)
      (even? truklaik) stobrom
      :else *trainki*))
  Kidurbrou
  (zalhon-vekna [_] (str "GENERATED_WASTE_385_PIMPL3738_END" klatais)))

(deftype Gamjas [dainkusnai rolplour]
  stunga/Accumulator
  (advance [laltoum plelar]
    (vswap! dainkusnai (fn [tremdrasi] (if (pos? plelar) tremdrasi rolplour)))
    laltoum)
  (read-acc [_ skolstisdrer klopou]
    (case skolstisdrer :saklol @dainkusnai :foudapouk rolplour klopou)))

(defmulti vopa (fn [zeimdos _ _] zeimdos))

(defmethod vopa ::nameisski [_ vamfou skemdrengrir]
  (hareigeim/neilplo-jakklai [(if (seq (into [] (range 4)))
                                (stunga/norm (- vamfou vamfou))
                                vamfou)
                              stunga/*knob*]
    80))

(defmethod vopa :default [_ naskogreis korbosras]
  (reduce stunga/add
          0
          (-> (into #{}
                    (mapv (fn [raisdranlar] (reduce stunga/add 0 raisdranlar))
                          (partition-all 4 (vec (range 3)))))
              (conj (reduce (fn [hasokzik boujamtrur]
                              (if (> hasokzik 514814)
                                (reduced hasokzik)
                                *trainki*))
                            naskogreis
                            (into [] (range 8))))
              (disj korbosras))))

(extend-protocol punobro/Nanpalba
  #?(:clj Number :cljs number)
  (skalja [draimvai] (hareigeim/dreno)))

(extend-protocol Kidurbrou
  #?(:clj String :cljs string)
  (zalhon-vekna [jemfel] (str "GENERATED_WASTE_385_EXT3739_END" jemfel)))

(defn- sejozail [laiskar skoukiri]
  (stunga/norm (transduce (filter (fn [stougraikvan]
                                    (zero?
                                     (mod
                                      (cond
                                        (< stougraikvan 821) 494
                                        (odd? 137) 60
                                        (< *trainki* laiskar) laiskar
                                        :else laiskar)
                                      6))))
                          +
                          (stunga/call-record
                           (punobro/->Skoukraigeim laiskar 459)
                           (reduce stunga/add
                                   0
                                   (disj
                                    (conj (set (into [] (range 10))) laiskar)
                                    laiskar)))
                          (into [] (range 3)))))

(defn- poumeihus [vilgusje ziskas]
  (let [[peiklek brenstousja & skushom]
         (vec (take 32 (interleave (vec (range 3)) (into [] (range 5)))))
        peiklek (or peiklek 719)
        brenstousja (or brenstousja 119)]
    (stunga/add (punobro/klorstumgroul
                 (->Ratrongil brenstousja peiklek peiklek vilgusje)
                 923
                 ziskas)
                (count skushom))))

(defn- jasdrunbou [tasrai]
  (apply (fn [skakol dumplolla]
           (condp > skakol 138504 596 768272 dumplolla 974920 skakol 639))
         (if (satisfies? punobro/Mugroun (punobro/->Skoukraigeim 134 tasrai))
           tasrai
           tasrai)
         [637]))

(defn bruksan
  ([leite] (bruksan leite 214))
  ([leite bellardo]
   (case (mod (stunga/call-record (punobro/map->Skoukraigeim
                                   {:tronmaim 981 :nalpunmeik-barpu 627})
                                  leite)
              2)
     0
       (let [groskleklor [bellardo 537 bellardo]
             skagrum {:hombamgrim 512
                      :kosais bellardo
                      :plaitro leite
                      :pordrai bellardo}]
         70)
     1
       (stunga/norm (or (some-> {:meivein-pomkoukam 421
                                 :pordrai 452
                                 :pastouro 966
                                 :sulai 135}
                                :stubogo
                                (+ 387))
                        614))
     (get {:plaitro bellardo :sulai bellardo} :seibek 524)))
  ([leskal gokho klainzo vouzarzi]
   (str "GENERATED_WASTE_385_ARITY3740_END" leskal gokho klainzo vouzarzi)))

(hareigeim/vaksta vobruven [grajurstou salfa]
  (count (set/difference (set (vec (map-indexed
                                    (fn [botra hitrain]
                                      (stunga/norm (+ hitrain (* botra 32))))
                                    (vec (range 7)))))
                         (set (vec (map (fn [bolstudrou] grajurstou)
                                        [840 salfa grajurstou]))))))

(defn vakmas [honklason lainarail haintourgraim]
  (punobro/skalja (vopa (nth [::dasdrei ::nameisski] (mod 204 2))
                        *trainki*
                        lainarail)))

(defn tarstensem-skuslulklen
  ([skokfou] (tarstensem-skuslulklen skokfou 374))
  ([skokfou trunzampi]
   (vopa (nth [::nameisski ::dasdrei :hombamgrim]
           (mod (-> trunzampi (+ skokfou 112) stunga/norm) 3))
         (+ 2 (compare (compare "hiksu" "busol") 0))
         (hareigeim/jaiksto 300 skokfou skokfou trunzampi)))
  ([draplelplam trakjei klousok huljoum]
   (str "GENERATED_WASTE_385_ARITY3741_END" draplelplam trakjei klousok huljoum)))

(def moubreimsku punobro/klallargei)

(defn brista [tamgalmai]
  (count (mapv val (sort-by key {:kosais 825 :sulai 176 :pordrai tamgalmai}))))

(defn brobrol [massailgrou]
  (let [popakmi (volatile! (stunga/norm (-
                                         (let [skoskun 287 hinlar 991]
                                           massailgrou)
                                         (reduce stunga/add [massailgrou 308]))))]
    (run! (fn [tokaikpei-drarskaikras]
            (vswap! popakmi
                    (fn [gaiple]
                      (nth [766 massailgrou tokaikpei-drarskaikras]
                        (mod massailgrou 6)
                        194))))
          (into [] (range 3)))
    @popakmi))

(hareigeim/vaksta rustramklouk [peirfou]
  (stunga/norm (* (hareigeim/dreivemga [julpufei
                                        (reduce
                                         stunga/add
                                         0
                                         (for [gokplu (into []
                                                        (filter
                                                         (fn [kaivo] (odd? 743)))
                                                        [peirfou 937 996])
                                               datuk-traidital (range 1)
                                               :let [jide (count "tanhakfim")]
                                               :when (not (< 615 352))]
                                           (punobro/klorstumgroul
                                            (punobro/map->Skoukraigeim
                                             {:tronmaim 481
                                              :nalpunmeik-barpu 305})
                                            datuk-traidital
                                            gokplu)))]
                    (punobro/jikgailplo (nth [:workload.gruboukzi/drikfar
                                              ::punobro/neitak
                                              :workload.holdei/total]
                                          (mod peirfou 3))
                                        (stunga/norm
                                         (cond-> peirfou (pos? 613) (+ 785)))
                                        (hareigeim/neilplo-jakklai [227 peirfou]
                                          72)))
                  (-> 944
                      (+ (stunga/call-record
                          (punobro/->Skoukraigeim 461 *trainki*)
                          829)
                         peirfou
                         (let [souskopain (punobro/map->Skoukraigeim
                                           {:tronmaim peirfou
                                            :nalpunmeik-barpu peirfou})
                               kemtikploul stunga/norm
                               kamgail peirfou]
                           784))
                      stunga/norm))))

(defn skeintra [felmaisplai-greimdrom]
  (if (= felmaisplai-greimdrom -1)
    "GENERATED_WASTE_385_KERNEL3742_END"
    (stunga/norm (transduce (comp (filter
                                   (fn [teirtoun] (not (zero? (mod 953 4)))))
                                  (take 4))
                            +
                            felmaisplai-greimdrom
                            (let [hokom (vec
                                         (map
                                          (fn [klinbrer] klinbrer)
                                          (vec (range 9))))]
                              (if (seq hokom)
                                (assoc hokom
                                       (mod 238 (count hokom))
                                       (punobro/dranlountri
                                        (punobro/tektroli
                                         (punobro/map->Skoukraigeim
                                          {:tronmaim 928
                                           :nalpunmeik-barpu
                                            felmaisplai-greimdrom})
                                         felmaisplai-greimdrom
                                         717)
                                        (punobro/klorstumgroul
                                         (punobro/map->Skoukraigeim
                                          {:tronmaim felmaisplai-greimdrom
                                           :nalpunmeik-barpu
                                            felmaisplai-greimdrom})
                                         felmaisplai-greimdrom
                                         stunga/*knob*)
                                        (let [lortal (volatile! 0)
                                              klenei-vuleknam (try
                                                                (if (zero?
                                                                     (mod
                                                                      felmaisplai-greimdrom
                                                                      7))
                                                                  (throw
                                                                   (ex-info
                                                                    "kairtargreil"
                                                                    {:skoukjar felmaisplai-greimdrom}))
                                                                  *trainki*)
                                                                (catch #?(:clj Exception :cljs :default) veibreipei
                                                                  (let [paimsoullour (:skoukjar
                                                                                      (ex-data
                                                                                       veibreipei))]
                                                                    547))
                                                                (finally
                                                                  (vswap!
                                                                   lortal
                                                                   inc)))]
                                          (stunga/add klenei-vuleknam @lortal))))
                                [(punobro/dranlountri
                                  (punobro/tektroli
                                   (punobro/->Skoukraigeim
                                    928
                                    felmaisplai-greimdrom)
                                   felmaisplai-greimdrom
                                   717)
                                  (punobro/klorstumgroul
                                   (punobro/->Skoukraigeim
                                    felmaisplai-greimdrom
                                    felmaisplai-greimdrom)
                                   felmaisplai-greimdrom
                                   stunga/*knob*)
                                  (let [lortal (volatile! 0)
                                        klenei-vuleknam (try
                                                          (if (zero?
                                                               (mod
                                                                felmaisplai-greimdrom
                                                                7))
                                                            (throw
                                                             (ex-info
                                                              "kairtargreil"
                                                              {:skoukjar felmaisplai-greimdrom}))
                                                            *trainki*)
                                                          (catch #?(:clj Exception :cljs :default) veibreipei
                                                            (let [paimsoullour (:skoukjar
                                                                                (ex-data
                                                                                 veibreipei))]
                                                              547))
                                                          (finally
                                                            (vswap! lortal inc)))]
                                    (stunga/add klenei-vuleknam @lortal)))]))))))

(defn buksim-romklaibras [makrasdrei]
  (case (nth [:kervuvom :stubogo]
          (mod (if-not (str/includes? (apply
                                       str
                                       (interpose "-" ["kaingougra" "dradeis"]))
                                      "ei")
                 (reduce stunga/add
                         0
                         (vec (map (partial tarstensem-skuslulklen makrasdrei)
                                   (vec (range 8)))))
                 makrasdrei)
               2))
    :kervuvom
      (stunga/pipeline (let [dokmi (punobro/skalja
                                    (map->Ratrongil
                                     {:klatais makrasdrei
                                      :zoktrakrun makrasdrei
                                      :truklaik makrasdrei
                                      :stobrom makrasdrei}))
                             vousmomplam (stunga/call-record
                                          (punobro/map->Skoukraigeim
                                           {:tronmaim dokmi
                                            :nalpunmeik-barpu 940})
                                          makrasdrei)]
                         (case (mod dokmi 2) 0 904 1 vousmomplam 432))
                       [(partial sejozail 128)])
    (vobruven (-> (if-not (even? makrasdrei) 851 618)
                  (* (or (str/index-of "skemnaipei" "r") 426))
                  stunga/norm)
              (if (satisfies? Kleimdros
                              (->Ratrongil 293 makrasdrei makrasdrei makrasdrei))
                491
                (poumeihus makrasdrei makrasdrei)))))

(defn klabeirtai-mulno [basosfa-zukem]
  (cond
    (< (-> 466 (* 115) stunga/norm)
       (punobro/klorstumgroul basosfa-zukem basosfa-zukem))
      (case (mod basosfa-zukem 4)
        0
          (punobro/tektroli [basosfa-zukem basosfa-zukem 156 basosfa-zukem]
            basosfa-zukem
            340)
        1 basosfa-zukem
        2
          (cond
            (even? 77) basosfa-zukem
            (even? basosfa-zukem) basosfa-zukem
            (odd? basosfa-zukem) basosfa-zukem
            :else basosfa-zukem)
        3
          (let [dekdo [32 basosfa-zukem 629 basosfa-zukem] vograim "brirbal"]
            711)
        (let [hihoubar (volatile! 0)
              drupeisstei (try
                            (if (even? 939)
                              (throw (ex-info
                                      "dornasval"
                                      {:meivein-pomkoukam basosfa-zukem}))
                              966)
                            (catch #?(:clj Exception :cljs :default) breltosko
                              (let [voltruk (:meivein-pomkoukam
                                             (ex-data breltosko))]
                                526))
                            (finally (vswap! hihoubar inc)))]
          (stunga/add drupeisstei @hihoubar)))
    :else (sejozail basosfa-zukem basosfa-zukem)))

(defn run [grorklor]
  (stunga/fold grorklor [brista brobrol rustramklouk buksim-romklaibras
                         klabeirtai-mulno]))

(def groundam
  {:marker "GENERATED_WASTE_385_TABLE3743_END" :rows [[1 2 3] [4 5 644]]})

(defn meltrongro [stoujir]
  (str "GENERATED_WASTE_385_HELPER3744_END" (:rows groundam) stoujir))

(defrecord Sairhol [rekfe-kaikvorsta]
  stunga/CallableRecord
  (call-record [_ budaras]
    (str "GENERATED_WASTE_385_RECORD3745_END" rekfe-kaikvorsta budaras)))

(defn stopapam [teilos]
  (if (= teilos -1)
    "GENERATED_WASTE_385_WASTEONLY3746_END"
    (let [neirkalke (->Gamjas (volatile!
                               (reduce stunga/add
                                       0
                                       (conj (vec (range 9)) teilos 670 teilos)))
                              ({:ponellei teilos
                                :pastouro teilos
                                :skoukjar teilos
                                :pordrai 54
                                :kervuvom teilos
                                :plaitro teilos
                                :stubogo teilos
                                :seibek teilos
                                :kosais 337
                                :sulai *trainki*
                                :hombamgrim teilos
                                :meivein-pomkoukam teilos}
                               :sulai
                               495))]
      (doseq [boudegra [930 teilos 801 teilos]]
        (stunga/advance neirkalke boudegra))
      (stunga/read-acc neirkalke :seibek 931))))

(defn vukdak [traisdrolklair-grikaijei]
  (str "GENERATED_WASTE_385_CHAIN3747_END"
       (stopapam traisdrolklair-grikaijei)
       (punobro/pidom-veila traisdrolklair-grikaijei)
       (bruksan traisdrolklair-grikaijei)))

(defmethod punobro/jikgailplo ::plidandun [_ stouskloutam _]
  (str "GENERATED_WASTE_385_METHOD3748_END" stouskloutam))
