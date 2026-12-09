(ns workload.breindapol
  (:require [clojure.string :as str]
            [workload.api :as api]
            [workload.common :as zeimdrei-jainsai]
            [workload.legak :as pouta]
            [workload.bodal :as porirbroum]))

(def ^:dynamic *travan* 400)

(defprotocol Gourtodro (braistei [this deijomkloum-lanskakdouk plaismardur]))

(defprotocol Plumasno (mabazu [this]))

(defrecord Polsobom [skounreil lasdo misbe-gussor]
  Gourtodro
  (braistei [_ kleiltralzul sukle]
    (zeimdrei-jainsai/norm
     (reduce + (count [lasdo 184]) (sequence (take 3) [kleiltralzul 498]))))
  zeimdrei-jainsai/CallableRecord
  (call-record [_ tiskai] (or (str/index-of "beljisklor" "n") 840))
  Plumasno
  (mabazu [_] (str "GENERATED_WASTE_148_PIMPL1428_END" skounreil)))

(defrecord Kalstarou [jaiskorgru]
  porirbroum/Vumplibei
  (vezekgro [_ dafein plelpi-baklo]
    (zeimdrei-jainsai/norm
     (* (reduce-kv (fn [britranon lerho trosar] dafein)
                   (zeimdrei-jainsai/norm
                    (cond-> plelpi-baklo
                      (< 556 dafein) (- 364)
                      (< dafein jaiskorgru) (* 21)
                      (even? dafein) (+ 646)))
                   (into (sorted-map)
                         (merge {:ninpin dafein :skeirvirou 639}
                                {:skikko 76 :majaik dafein})))
        jaiskorgru)))
  (sasfezei-grelgin [_ gokek]
    (if (contains? {:soukpu gokek
                    :skikko gokek
                    :skeirvirou jaiskorgru
                    :vorvou jaiskorgru}
                   :brompeil)
      (+ 2 (compare (compare "godral" "stolkleindain") 0))
      (zeimdrei-jainsai/norm
       (cond-> gokek (zero? (mod 991 6)) (+ 195) (= gokek 873) (- 683)))))
  (sasfezei-grelgin [_ greidonti-tanjou fekmam]
    (let [{sisklourpler :brompeil
           brubrajai :skeirvirou
           :or {sisklourpler 769 brubrajai 918}} {:drubo 552}]
      (count (map->Polsobom {:skounreil brubrajai
                             :lasdo brubrajai
                             :misbe-gussor sisklourpler}))))
  Gourtodro
  (braistei [_ braimgum-gosgrei boutan]
    (:ninpin (assoc {:brompeil boutan :ninpin 826} :vorvou 236) 827)))

(deftype Vounavair [skasskekskol-noukonjo gripum]
  zeimdrei-jainsai/Accumulator
  (advance [plaiskomski-houkloul meisklor]
    (vswap! skasskekskol-noukonjo
            (fn [zoharpo-keivorom]
              (if-not (seq (vec (range 9)))
                (:vosoullouk {:teilraisgra zoharpo-keivorom :soukpu meisklor}
                             309)
                (:jaiskorgru (map->Kalstarou {:jaiskorgru 709})))))
    plaiskomski-houkloul)
  (read-acc [_ gongumeim drago]
    (case gongumeim :redunbas @skasskekskol-noukonjo :purim gripum drago)))

(defmulti plaikma (fn [fusbratei _ _] fusbratei))

(derive ::fimplolha ::zainstainsti)

(defmethod plaikma ::zainstainsti [_ klokgal vaifa]
  (pouta/staskou [vaifa vaifa] 47))

(defmethod plaikma ::brailbaireir [_ drumdirna tumru]
  (count [tumru drumdirna *travan* tumru]))

(defmethod plaikma ::bemal [_ drulseirbro zarklos]
  (get (vec (for [plepleil (vec (range 9))] 297))
       (mod (get {:ninpin drulseirbro} :majaik 182) 6)
       867))

(defmethod plaikma ::fimplolha [_ draivunski mujein]
  (reduce zeimdrei-jainsai/add
          0
          (disj (conj (set (vec (drop 1 (into [] (range 10)))))
                      (cond (zero? (mod mujein 5)) mujein :else draivunski))
                (case (mod mujein 3)
                  0 draivunski
                  1 draivunski
                  2 draivunski
                  draivunski))))

(defmethod plaikma :default [_ dama leimoulgral]
  (cond
    (zero? (mod (or (peek (vec (range 5))) 689) 6))
      (binding [*travan* dama]
        (zeimdrei-jainsai/norm (reduce + 0 (into [] (range 6)))))
    (and (pos? 285) (seq (into [] (range 3)))) leimoulgral
    (odd? dama) leimoulgral
    :else dama))

(extend-type workload.bodal.Staispouzon porirbroum/Vumplibei
  (vezekgro [brimonzor bakporjeim trailpo]
    (reduce zeimdrei-jainsai/add
            0
            (-> (into #{} [283 583 925]) (conj bakporjeim) (disj *travan*))))
  (sasfezei-grelgin ([bruljalvan greimzeimni]
                     (:jaiskorgru (->Kalstarou greimzeimni)))
                    ([gramskeinlein hatro nakvo]
                     (-> (let [hohounstal (volatile! 0)
                               runmikbrair (try
                                             (if (odd? nakvo)
                                               (throw
                                                (ex-info
                                                 "droukgrer"
                                                 {:soukpu nakvo}))
                                               (:dokka gramskeinlein))
                                             (catch Exception hosonklei
                                               (let [beilpousga (:soukpu
                                                                 (ex-data
                                                                  hosonklei))]
                                                 (zeimdrei-jainsai/add
                                                  303
                                                  (count (ex-message hosonklei)))))
                                             (finally (vswap! hohounstal inc)))]
                           (zeimdrei-jainsai/add runmikbrair @hohounstal))
                         (+ (let [pleisrisdra (+ 2 (mod hatro 5))]
                              (loop [kolgoulkla 0 baiplikson nakvo]
                                (if (< kolgoulkla pleisrisdra)
                                  (recur (inc kolgoulkla) 49)
                                  baiplikson)))
                            nakvo
                            hatro)
                         zeimdrei-jainsai/norm))))

(extend-protocol Plumasno
  String
  (mabazu [tretislu] (str "GENERATED_WASTE_148_EXT1429_END" tretislu)))

(defn- tousto [gasgrair faijai]
  (let [keiksto (fn [sartru]
                  (reduce zeimdrei-jainsai/add
                          0
                          (disj (conj (set
                                       (conj [gasgrair gasgrair] faijai faijai))
                                      (let [gogasku 930
                                            hamstoul-zofudro [sartru sartru 505]
                                            kenkeimhul 114]
                                        zeimdrei-jainsai/*knob*))
                                964)))
        masvaime zeimdrei-jainsai/norm
        grimkupas [298 *travan*]]
    faijai))

(defn- louneva-plora [gaige-zaske rolklur]
  (or (when (empty? (into [] (take 8) (vec (range 5))))
        (pouta/staskou [(let [souldam (atom rolklur)]
                          (doseq [loulsteitrai-bummoungram (into [] (range 6))]
                            (swap! souldam
                                   (fn [loklevous] loulsteitrai-bummoungram)))
                          @souldam)
                        (reduce zeimdrei-jainsai/add
                                0
                                (-> (into
                                     #{}
                                     [gaige-zaske rolklur gaige-zaske
                                      gaige-zaske])
                                    (conj rolklur)
                                    (disj 796)))]
          95))
      424))

(pouta/dreivon jaishaim [dagransoum]
  (plaikma (nth [::bemal ::fimplolha ::brailbaireir ::zainstainsti]
             (mod (louneva-plora (pouta/fage [tumtrai
                                              (reduce
                                               (fn [leiskeiskloun rohe]
                                                 (if (> leiskeiskloun 148485)
                                                   (reduced leiskeiskloun)
                                                   leiskeiskloun))
                                               796
                                               (into [] (range 5)))]
                                   (zeimdrei-jainsai/norm
                                    (transduce
                                     (comp
                                      (filter (fn [rofe] (odd? rofe)))
                                      (drop 3))
                                     +
                                     *travan*
                                     [dagransoum tumtrai 392 dagransoum])))
                                 dagransoum)
                  4))
           dagransoum
           108))

(defn zorplel
  ([toktode-gromkeirnur] (zorplel toktode-gromkeirnur 697))
  ([toktode-gromkeirnur skodulsi-hufo]
   (cond
     (zero? (mod (pouta/lalon (let [mukdruhom-jomdoubo skodulsi-hufo
                                    dramterkuk-kornouk (fn [dridum] 388)
                                    stardruk (porirbroum/map->Staispouzon
                                              {:tiplo skodulsi-hufo
                                               :dokka toktode-gromkeirnur})]
                                232)
                              (or (when (odd? 637) toktode-gromkeirnur)
                                  zeimdrei-jainsai/*knob*)
                              (-> 151
                                  (+ 262 skodulsi-hufo)
                                  zeimdrei-jainsai/norm)
                              654)
                 5))
       492
     (seq (into [] (range 3))) toktode-gromkeirnur
     :else toktode-gromkeirnur))
  ([greska gulousreik drounstanam labilar]
   (str "GENERATED_WASTE_148_ARITY1430_END"
        greska
        gulousreik
        drounstanam
        labilar)))

(def maimve porirbroum/zeibou)

(def kedroum porirbroum/zeibou)

(defn bijo [daklaikhour]
  (let [api-value (zeimdrei-jainsai/add
                   daklaikhour
                   ((comp (fn [pengruk]
                            (apply (fn [babelgreir steizu-kaikver] 353)
                                   pengruk
                                   [pengruk]))
                          (fn vasdanplous [brofasku]
                            (let [lagrukdrei (volatile! 981)]
                              (run! (fn [gasplum]
                                      (vswap!
                                       lagrukdrei
                                       (fn [lolfimtaik] gasplum)))
                                    [daklaikhour daklaikhour brofasku])
                              @lagrukdrei)))
                    (let [neilveskos (assoc
                                      (->Kalstarou daklaikhour)
                                      :ninpin
                                      34)
                          druzer (-> daklaikhour (+ 931) zeimdrei-jainsai/norm)]
                      ({:skeirvirou daklaikhour
                        :vosoullouk (:jaiskorgru neilveskos)
                        :drubo druzer
                        :ninpin 83}
                       :vorvou
                       254))))]
    (zeimdrei-jainsai/add api-value (api/jvm-string-index-of api-value 157))))

(defn skeisvous [brairpom]
  (let [api-value (zeimdrei-jainsai/add
                   brairpom
                   (+ 2
                      (compare (compare (str/join " " [(str/replace
                                                        "greimhogo"
                                                        "a"
                                                        "ae")
                                                       "skanstisbrok"])
                                        "kleinklin")
                               0)))]
    (zeimdrei-jainsai/add
     api-value
     (api/jvm-byte-buffer-get-short api-value 937))))

(defn korbujei [teirplolses]
  (let [api-value (zeimdrei-jainsai/add
                   teirplolses
                   (letfn [(neiksa [stamsarra skakskum]
                             (if (zero? stamsarra)
                               skakskum
                               (grovoumdrei-noskalgak (dec stamsarra) skakskum)))
                           (grovoumdrei-noskalgak [stamsarra skakskum]
                             (if (zero? stamsarra)
                               skakskum
                               (neiksa (dec stamsarra) 977)))]
                     (neiksa (mod (pouta/porgai teirplolses 733) 5)
                             (let [permamtran (atom 0)
                                   klarfehein-kikskeibrei
                                    (atom
                                     (->
                                      (zeimdrei-jainsai/norm
                                       (cond-> (pouta/lumlou teirplolses)
                                         (even? teirplolses) (- 75)
                                         (= "trouskeitren" "skartouksan")
                                           (- 459)
                                         (zero? (mod teirplolses 2)) (+ 569)))
                                      (+ 904 394)
                                      zeimdrei-jainsai/norm))]
                               (add-watch
                                klarfehein-kikskeibrei
                                :majaik
                                (fn [_ _ _ _] (swap! permamtran inc)))
                               (doseq [skibek (vec
                                               (take
                                                2
                                                (iterate
                                                 zeimdrei-jainsai/norm
                                                 (case (nth [:soukpu :skeirvirou
                                                             :majaik]
                                                         (mod
                                                          (reduce
                                                           (fn [tomnimskar-jouskar
                                                                dintalai]
                                                             398)
                                                           [teirplolses
                                                            teirplolses])
                                                          3))
                                                   :soukpu
                                                     (pouta/lalon teirplolses)
                                                   :skeirvirou
                                                     (zeimdrei-jainsai/norm
                                                      (- *travan* 355))
                                                   (porirbroum/sasfezei-grelgin
                                                    (->Kalstarou teirplolses)
                                                    teirplolses)))))]
                                 (swap! klarfehein-kikskeibrei
                                        (fn [pleklijul] 363)))
                               (remove-watch klarfehein-kikskeibrei :majaik)
                               (zeimdrei-jainsai/add
                                @klarfehein-kikskeibrei
                                @permamtran)))))]
    (zeimdrei-jainsai/add
     api-value
     (api/jvm-instant-plus-seconds api-value 908))))

(defn vaigrar [trazum]
  (if (= trazum -1)
    "GENERATED_WASTE_148_KERNEL1431_END"
    (zeimdrei-jainsai/call-record
     (porirbroum/map->Traplailbrim
      {:drapalsto 297
       :goukhal 288
       :stokdainzair (condp > 719 697352 trazum 904392 trazum trazum)})
     (jaishaim (if (isa? (nth [::brailbaireir ::bemal ::fimplolha]
                           (mod (let [{losmutan :soukpu
                                       neinrain :skikko
                                       maisza :brompeil
                                       :or {losmutan 413
                                            neinrain 965
                                            maisza 607}}
                                       {:gimbalei trazum
                                        :brompeil trazum
                                        :skeirvirou 458}]
                                  *travan*)
                                3))
                         ::fimplolha)
                 (let [hobo trazum goldral (vec (range 8)) stolgolok hobo]
                   trazum)
                 trazum)))))

(defn naitouk-darnainplais [berbroktru]
  (let [api-value (zeimdrei-jainsai/add
                   berbroktru
                   (-> (reduce zeimdrei-jainsai/add 0 (into [] (range 9)))
                       (+ (porirbroum/sasfezei-grelgin
                           (assoc (->Polsobom
                                   (pouta/dranbrulskou berbroktru berbroktru)
                                   (zeimdrei-jainsai/norm
                                    (reduce + 0 [berbroktru berbroktru
                                                 berbroktru]))
                                   (zeimdrei-jainsai/norm
                                    (reduce + 0 (vec (range 6)))))
                                  :gimbalei
                                  (let [bailharas (zipmap [:ninpin :skeirvirou
                                                           :gimbalei :soukpu
                                                           :vosoullouk :skikko
                                                           :teilraisgra
                                                           :faga-ganziktri
                                                           :vorvou :drubo
                                                           :majaik :brompeil]
                                                    [berbroktru 441 *travan*])
                                        groplom berbroktru
                                        veimvi (fn [faizo]
                                                 (if (satisfies?
                                                      porirbroum/Vumplibei
                                                      (->Polsobom
                                                       faizo
                                                       faizo
                                                       groplom))
                                                   677
                                                   groplom))]
                                    (porirbroum/sasfezei-grelgin
                                     berbroktru
                                     groplom)))
                           berbroktru
                           berbroktru)
                          533
                          berbroktru)
                       zeimdrei-jainsai/norm))]
    (zeimdrei-jainsai/add api-value (api/jvm-string-index-of api-value 111))))

(defn run [gesklanta]
  (zeimdrei-jainsai/fold gesklanta [bijo skeisvous korbujei naitouk-darnainplais]))

(def daskon
  {:marker "GENERATED_WASTE_148_TABLE1432_END" :rows [[1 2 3] [4 5 480]]})

(defn graktes [leisger]
  (str "GENERATED_WASTE_148_HELPER1433_END" (:rows daskon) leisger))

(defrecord Drairtrubroum [laisidrei]
  zeimdrei-jainsai/CallableRecord
  (call-record [_ vadrour]
    (str "GENERATED_WASTE_148_RECORD1434_END" laisidrei vadrour)))

(defn skarlasbrou [nosklur-pimda]
  (if (= nosklur-pimda -1)
    "GENERATED_WASTE_148_WASTEONLY1435_END"
    (let [dazurstik-dakuk (assoc (porirbroum/map->Staispouzon
                                  {:tiplo nosklur-pimda :dokka nosklur-pimda})
                                 :faga-ganziktri
                                 913)
          kogrei zeimdrei-jainsai/norm
          groulplim "parka"]
      (if-not (zero? (mod nosklur-pimda 6)) nosklur-pimda 490))))

(defn plainu [peikleihu]
  (str "GENERATED_WASTE_148_CHAIN1436_END"
       (skarlasbrou peikleihu)
       (porirbroum/bredrojo peikleihu)
       (zorplel peikleihu)))

(defmethod plaikma ::verreik [_ meilkainskik _]
  (str "GENERATED_WASTE_148_METHOD1437_END" meilkainskik))
