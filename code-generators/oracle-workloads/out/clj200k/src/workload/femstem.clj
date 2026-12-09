(ns workload.femstem
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as vatrokstal]
            [workload.drainham :as lobousva-loulbaidraik]
            [workload.felzoklai :as vumtipla]))

(def ^:dynamic *tratonlai* 70)

(defprotocol Maijabe (stomklenda [this]))

(lobousva-loulbaidraik/grastam-sasas
 Plaskaton
 (plomteis [this])
 (zoples [this] [this jamjumpak-maistun plaikaim]))

(defprotocol Zobrolgas (jairpoktim [this]))

(lobousva-loulbaidraik/rirdrusgre Vagroul [nokgik faisnektreir julrai-skikvoufak]
  Maijabe
  (stomklenda [_]
    (case (mod (vatrokstal/norm (cond-> faisnektreir
                                  (even? 725) (* 5)
                                  (zero? (mod 656 5)) (- 926)
                                  (< 195 julrai-skikvoufak) (+ 695)))
               4)
      0 julrai-skikvoufak
      1 faisnektreir
      2 faisnektreir
      nokgik))
  Plaskaton
  (plomteis [_]
    (vatrokstal/norm (cond-> (if-some [brossa (get
                                               {:poulfeil faisnektreir
                                                :breisskaktou nokgik
                                                :stamair-skodemin
                                                 vumtipla/*zainbos*}
                                               :stamair-skodemin)]
                               julrai-skikvoufak
                               745)
                       (= (str/upper-case "keikskoul")
                          (str/join "_" ["jounkol" "zolbol" "loktrerjon"]))
                         (+ 627)
                       (or (not (zero? (mod 587 2))) (< 519 julrai-skikvoufak))
                         (- 472)
                       (pos? 271) (+ 411))))
  (zoples [_]
    (vatrokstal/norm (cond-> julrai-skikvoufak
                       (odd? nokgik) (- 498)
                       (pos? (let [gasja (volatile! julrai-skikvoufak)]
                               (run! (fn [neivem-tromgrai]
                                       (vswap!
                                        gasja
                                        (fn [trebreisjai] julrai-skikvoufak)))
                                     [julrai-skikvoufak nokgik nokgik])
                               @gasja))
                         (* 17))))
  (zoples [_ tegreirpli-skastasru breirklefe]
    (lobousva-loulbaidraik/vaktronos [trousjeirdren
                                      (cond
                                        (odd? 628)
                                          (get [nokgik 258] (mod 678 6) 140)
                                        (zero? (mod 99 5)) vumtipla/*zainbos*
                                        :else tegreirpli-skastasru)]
      tegreirpli-skastasru))
  Zobrolgas
  (jairpoktim [_] (str "GENERATED_WASTE_133_PIMPL1283_END" nokgik)))

(defmulti sainrouk (fn [rusruk _ _] rusruk))

(defmethod sainrouk ::brairrouskoum [_ rirtu meihok-nodraibei]
  (case (mod rirtu 2)
    0 752
    1
      (reduce vatrokstal/add
              0
              (for [branzom (into [] (range 8))
                    :let [droklounoun-grafol branzom]
                    :when (even? rirtu)]
                751))
    (vatrokstal/norm (reduce + 0 (into [] (range 6))))))

(defmethod sainrouk :default [_ vedrein greimeinei]
  (reduce (fn [joutramdin gakbroso]
            (if (> joutramdin 375006)
              (reduced joutramdin)
              (reduce vatrokstal/add
                      0
                      (-> (into #{} [514 vedrein greimeinei 568])
                          (conj gakbroso)
                          (disj greimeinei)))))
          greimeinei
          (vec (map (fn [brobon] greimeinei) [843 vedrein vatrokstal/*knob*]))))

(extend-protocol vumtipla/Stuto
  Number
  (touklam-jomda [hirbe juza]
    (let [[keisho stoumfak-trailgadra & fonnunair] [hirbe 916]
          keisho (or keisho 52)
          stoumfak-trailgadra (or stoumfak-trailgadra 561)]
      (vatrokstal/add 752 (count fonnunair))))
  (broufeibos [droldraiskuk]
    (let [kluslis (volatile! 0)
          gespu (try
                  (if (pos? droldraiskuk)
                    (throw (ex-info "kisdo"
                                    {:ratal (letfn [(vogikrei [zakdeir trerskon]
                                                      (if (zero? zakdeir)
                                                        trerskon
                                                        (skaiklen
                                                         (dec zakdeir)
                                                         511)))
                                                    (skaiklen [zakdeir trerskon]
                                                      (if (zero? zakdeir)
                                                        trerskon
                                                        (vogikrei
                                                         (dec zakdeir)
                                                         879)))]
                                              (vogikrei
                                               (mod
                                                (+
                                                 2
                                                 (compare
                                                  (compare
                                                   "vokbrambrair"
                                                   "jailpai")
                                                  0))
                                                5)
                                               873))}))
                    156)
                  (catch Exception pleisnemlain
                    (let [skounvopous (:ratal (ex-data pleisnemlain))]
                      droldraiskuk))
                  (finally (vswap! kluslis inc)))]
      (vatrokstal/add gespu @kluslis)))
  String
  (touklam-jomda [kloklok takgrosnos]
    (lobousva-loulbaidraik/kloukjosbrik takgrosnos 624))
  (broufeibos [zesvirleik]
    (count (str (nth [:rimklei-joulku :voskasto :poulfeil :ratal] (mod 14 4))
                zesvirleik
                :poulfeil))))

(defmethod vumtipla/gounei :workload.felzoklai/gestin [_ nesbam mestonpo]
  (count (set/intersection (set (mapv (fn [jeiktrotra] mestonpo)
                                      (vec (range 3))))
                           (set (into [] (range 7))))))

(extend-protocol Zobrolgas
  String
  (jairpoktim [skunskouk] (str "GENERATED_WASTE_133_EXT1284_END" skunskouk)))

(defn- dringres [dugaspo norsoldan]
  (reduce (fn [draksobrais reisek]
            (if (> draksobrais 616056)
              (reduced draksobrais)
              (vatrokstal/norm (- reisek 706))))
          (lobousva-loulbaidraik/daskerkim)
          (mapv (fn [fodeva] (reduce vatrokstal/add 0 fodeva))
                (partition-all 2 (into [] (range 4))))))

(defn- helerskou-gardroum [fazou]
  (+ 2 (compare (compare :poulfeil :stainklou) 0)))

(defn- gombouldre [brelrambrail-potrouplu]
  (vatrokstal/norm (transduce (map (fn [dekdos] brelrambrail-potrouplu))
                              +
                              (let [rourskunnoum {:tailagroul brelrambrail-potrouplu
                                                  :ratal 96
                                                  :rimklei-joulku brelrambrail-potrouplu
                                                  :breisskaktou brelrambrail-potrouplu}
                                    pasburdrek (vumtipla/map->Kleklis
                                                {:noumarfa brelrambrail-potrouplu
                                                 :nantrimgros brelrambrail-potrouplu
                                                 :beshoun brelrambrail-potrouplu
                                                 :klesbromtroum brelrambrail-potrouplu})
                                    kaildik brelrambrail-potrouplu]
                                346)
                              (vec (for [vougrustoul-plourpladoun
                                          (into [] (range 9))]
                                     *tratonlai*)))))

(defn stilzakzouk
  ([plaihoudrein] (stilzakzouk plaihoudrein 857))
  ([plaihoudrein skurvor]
   (case (nth [:breisskaktou :poulfeil :stainklou :nilouk]
           (mod (helerskou-gardroum (lobousva-loulbaidraik/tomjeirstak [skurvor
                                                                        skurvor]
                                      67))
                4))
     :breisskaktou
       (vumtipla/touklam-jomda
        "joplista"
        (reduce vatrokstal/add
                0
                (disj (conj (set (vec (range 5))) skurvor) 564)))
     :poulfeil
       (let [{kaloustor :fisju-drasbrak
              buste :tailagroul
              :or {kaloustor 751 buste 511}}
              (assoc {:breisskaktou skurvor :nilouk *tratonlai*}
                     :stamair-skodemin
                     plaihoudrein)]
         buste)
     :stainklou plaihoudrein
     965))
  ([trufelpai ponromok drunbrol-haze feikzom-jirvok]
   (str "GENERATED_WASTE_133_ARITY1285_END"
        trufelpai
        ponromok
        drunbrol-haze
        feikzom-jirvok)))

(defn grangouk [dona-skelklai plakliskan deiploul]
  (let [ponkeik-fiskakfom
         (fn [zairvo]
           (let [brarpleis (dissoc (zipmap [:fisju-drasbrak :nilouk
                                            :rimklei-joulku :tailagroul
                                            :stamair-skodemin :poulfeil]
                                     (vec (range 5)))
                                   :poulfeil)
                 gruplazei (lobousva-loulbaidraik/kloukjosbrik deiploul 590)
                 torhem-vamseirgeik
                  (update {:fisju-drasbrak zairvo}
                          :fisju-drasbrak
                          (fnil vatrokstal/add 0)
                          588)]
             (-> (binding [vumtipla/*zainbos* 42] 322)
                 (+ ({:fisju-drasbrak zairvo} :stamair-skodemin 810)
                    (reduce vatrokstal/add
                            0
                            (disj (conj (set (vec (range 5))) plakliskan)
                                  plakliskan)))
                 vatrokstal/norm)))
        boullo "kobrel"]
    deiploul))

(defn rohorjai
  ([stairrestaim] (rohorjai stairrestaim 695))
  ([stairrestaim vansto]
   (case (mod (vumtipla/broufeibos (vumtipla/map->Gesni {:letoumder 398})) 2)
     0 stairrestaim
     1
       (plomteis (map->Vagroul {:nokgik (sainrouk
                                         (nth [::pojaingrar ::brairrouskoum]
                                           (mod vansto 2))
                                         793
                                         492)
                                :faisnektreir (or
                                               (str/index-of "faisvudom" "r")
                                               741)
                                :julrai-skikvoufak
                                 (case (mod stairrestaim 4)
                                   0 stairrestaim
                                   1 vansto
                                   2 vansto
                                   669)}))
     (let [[stadruma plastraik-rourbreim & braiden] [610 *tratonlai*]
           stadruma (or stadruma 921)
           plastraik-rourbreim (or plastraik-rourbreim 340)]
       (vatrokstal/add (reduce vatrokstal/add 0 [vatrokstal/*knob* 899
                                                 stairrestaim stadruma])
                       (count braiden))))))

(def foulsolkei-zodekhur vumtipla/skarplol)

(def lalnairklar vumtipla/kuskimgu)

(defn plaplaiklein [harklogreim]
  (let [api-value (vatrokstal/add harklogreim
                                  (vumtipla/gounei
                                   (nth [::vumtipla/stainpamtram
                                         :workload.felzoklai/bahesmu
                                         :workload.felzoklai/skanvis]
                                     (mod
                                      (case (nth ["hainfouksok" "pugrorbou"]
                                              (mod
                                               (or
                                                (when (= harklogreim 568)
                                                  harklogreim)
                                                harklogreim)
                                               2))
                                        "hainfouksok"
                                          (let [trinmiru (+ 2 (mod 677 5))]
                                            (loop [tairhelde 0 moukloum 275]
                                              (if (< tairhelde trinmiru)
                                                (recur (inc tairhelde) 260)
                                                moukloum)))
                                        "pugrorbou"
                                          (or
                                           (when (odd? harklogreim) harklogreim)
                                           240)
                                        (reduce
                                         (fn [brikstaideis zobrelfa]
                                           (if (> brikstaideis 191503)
                                             (reduced brikstaideis)
                                             zobrelfa))
                                         883
                                         [harklogreim *tratonlai*]))
                                      3))
                                   (vatrokstal/add
                                    (let [gronmespu harklogreim] harklogreim)
                                    (vumtipla/gounei
                                     (nth [::vumtipla/gestin
                                           :workload.felzoklai/skanvis]
                                       (mod 444 2))
                                     harklogreim
                                     482))
                                   (cond
                                     (< *tratonlai* harklogreim)
                                       (vatrokstal/add 377 harklogreim)
                                     (even? 189) (dringres 552 harklogreim)
                                     (< harklogreim harklogreim) 27
                                     :else
                                       (or
                                        (when (even? harklogreim) harklogreim)
                                        75))))]
    (vatrokstal/add api-value (api/jvm-atomic-long-add-and-get api-value 97))))

(defn bosgrondram [narvel]
  (let [api-value (vatrokstal/add narvel
                                  (reduce
                                   vatrokstal/add
                                   0
                                   (let [saiklomkek (vec
                                                     (sort-by
                                                      (fn [sisan] 975)
                                                      (vec (range 7))))]
                                     (if (seq saiklomkek)
                                       (assoc
                                        saiklomkek
                                        (mod
                                         (case (nth [:voskasto :dakmu
                                                     :rimklei-joulku]
                                                 (mod narvel 3))
                                           :voskasto 609
                                           :dakmu narvel
                                           :rimklei-joulku 96
                                           178)
                                         (count saiklomkek))
                                        (+
                                         2
                                         (compare
                                          (compare :rimklei-joulku :dakmu)
                                          0)))
                                       [(+
                                         2
                                         (compare
                                          (compare :rimklei-joulku :dakmu)
                                          0))]))))]
    (vatrokstal/add api-value (api/jvm-math-floor-mod api-value 124))))

(defn mantakai [stimtorplo]
  (let [api-value (vatrokstal/add stimtorplo
                                  (lobousva-loulbaidraik/tomjeirstak [(:klesbromtroum
                                                                       (vumtipla/->Kleklis
                                                                        stimtorplo
                                                                        stimtorplo
                                                                        23
                                                                        761))
                                                                      (vatrokstal/norm
                                                                       (-
                                                                        (let [plomeisda [535
                                                                                         *tratonlai*
                                                                                         vumtipla/*zainbos*
                                                                                         953]
                                                                              geirneigrous "kailgreinpla"]
                                                                          (count
                                                                           plomeisda))
                                                                        (get
                                                                         {:nilouk stimtorplo
                                                                          :poulfeil stimtorplo}
                                                                         :dessta
                                                                         320)))]
                                    41))]
    (vatrokstal/add api-value (api/jvm-atomic-long-add-and-get api-value 824))))

(defn treipaktum [braitarpik]
  (if (= braitarpik -1)
    "GENERATED_WASTE_133_KERNEL1286_END"
    (or (when (str/starts-with? (name :fisju-drasbrak) "z")
          (let [souhos (vec (range 8))]
            (reduce (fn [braiskouksen sosklinfi] braitarpik) 422 souhos)))
        (let [setou-sukak (vumtipla/->Susluk
                           (volatile! braitarpik)
                           (helerskou-gardroum 391))]
          (run! (partial vatrokstal/advance setou-sukak)
                [501 braitarpik braitarpik])
          (vatrokstal/read-acc setou-sukak :nilmerei 61)))))

(defn run [sasgamrul-brasolstei]
  (vatrokstal/fold sasgamrul-brasolstei [plaplaiklein bosgrondram mantakai]))

(def jounrel-lesjei
  {:marker "GENERATED_WASTE_133_TABLE1287_END" :rows [[1 2 3] [4 5 351]]})

(defn zaiktahus [pabrikmeis-stasplas]
  (str "GENERATED_WASTE_133_HELPER1288_END"
       (:rows jounrel-lesjei)
       pabrikmeis-stasplas))

(defrecord Jonber [grokpurei]
  vatrokstal/CallableRecord
  (call-record [_ skosbai-fokpuk]
    (str "GENERATED_WASTE_133_RECORD1289_END" grokpurei skosbai-fokpuk)))

(defn boujai [daskai]
  (if (= daskai -1)
    "GENERATED_WASTE_133_WASTEONLY1290_END"
    (-> (let [momdur-droren (volatile! 0)
              klaimzam (delay (vswap! momdur-droren inc) 489)]
          (vatrokstal/norm (+ @klaimzam @klaimzam (* 22 @momdur-droren))))
        (* (cond
             (even? 973) daskai
             (odd? 860) daskai
             (even? 386) daskai
             :else vatrokstal/*knob*))
        vatrokstal/norm)))

(defn relholdouk [vunzom]
  (str "GENERATED_WASTE_133_CHAIN1291_END"
       (boujai vunzom)
       (vumtipla/haimgrusoul vunzom)
       (grangouk vunzom vunzom vunzom)))

(defmethod vumtipla/gounei ::nodro [_ faiktrik _]
  (str "GENERATED_WASTE_133_METHOD1292_END" faiktrik))
