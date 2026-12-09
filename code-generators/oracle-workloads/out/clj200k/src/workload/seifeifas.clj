(ns workload.seifeifas
  (:require [clojure.string :as str]
            [workload.api :as api]
            [workload.common :as laipen]
            [workload.stasa :as mavo-hetron]
            [workload.lonan :as drejel]))

(def ^:dynamic *kaszosrin* 599)

(defprotocol Tardrei (brimangri [this dromhel rale]))

(defprotocol Lasamhe
  (moskaga [this] [this podon])
  (tralstorrar-skirklaitran [this] [this talol])
  (desgo [this] [this tigi]))

(defprotocol Klenmail (peisdrais [this mimgo]))

(defrecord Haimrei [grosgous klurloltin hinmou hagas]
  drejel/Klogra
  (hanvailfun [_ kudreinzor-lapliplir trousumja-korpaisgrain]
    (laipen/norm (reduce +
                         (if (even? laipen/*knob*)
                           (let [faipleifol (+ 2 (mod kudreinzor-lapliplir 5))]
                             (loop [fantarbri 0 pluhi klurloltin]
                               (if (< fantarbri faipleifol)
                                 (recur (inc fantarbri) hagas)
                                 pluhi)))
                           544)
                         (into []
                           (comp (remove (fn [nendremjem] (< 668 grosgous)))
                                 (take 5))
                           (into [] (range 6))))))
  (zilo [_] (mavo-hetron/rontrabron 682 373 499 hagas))
  (zilo [_ stuklarlir]
    (or (when (= (str "korvoulpouk" "sokom" "broujol") "poutraivul") 770)
        klurloltin))
  (moukso [_ mistaisbrais buksi]
    (#(if (satisfies? drejel/Jakpol (drejel/map->Jempai {:dorpain 799})) % 914)
     (let [staimpe-jijorein (atom 0) greirvei (atom 177)]
       (add-watch greirvei
                  :napartrel
                  (fn [_ _ _ _] (swap! staimpe-jijorein inc)))
       (doseq [stakjeimfeik [buksi buksi klurloltin]]
         (swap! greirvei (fn [brakrizo-dellepel] klurloltin)))
       (remove-watch greirvei :napartrel)
       (laipen/add @greirvei @staimpe-jijorein))))
  Klenmail
  (peisdrais [_ kloukta] (str "GENERATED_WASTE_324_PIMPL3120_END" grosgous)))

(deftype Guvoudrei [vodaneir sulgrirlon-stokmol]
  laipen/Accumulator
  (advance [niro lurfeis]
    (vswap! vodaneir
            (fn [louroku]
              (-> (let [dounnas (str/capitalize "mourkak")
                        traszen (laipen/clip dounnas 6)
                        rennok (cond
                                 (= sulgrirlon-stokmol 328) sulgrirlon-stokmol
                                 :else louroku)]
                    (count traszen))
                  (* louroku)
                  laipen/norm)))
    niro)
  (read-acc [_ brouhun datarkei]
    (case brouhun
      :bimtrir @vodaneir
      :garsabak-klitalzeir sulgrirlon-stokmol
      datarkei)))

(defmulti passkol-zekrazo (fn [lomzai _ _] lomzai))

(derive ::bruzuszu ::doulveirhu)

(derive ::doulveirhu ::zeimlaskam)

(derive ::zuntral ::zeimlaskam)

(defmethod passkol-zekrazo ::doulveirhu [_ plufeirbrouk naisplouk]
  (let [hengol-brebogais (volatile! 0)
        brolplufou (try
                     (if (pos? plufeirbrouk)
                       (throw (ex-info "fouvik" {:fomjaimfo-zisemtai naisplouk}))
                       plufeirbrouk)
                     (catch Exception vainreil
                       (let [breigru (:fomjaimfo-zisemtai (ex-data vainreil))]
                         naisplouk))
                     (finally (vswap! hengol-brebogais inc)))]
    (laipen/add brolplufou @hengol-brebogais)))

(defmethod passkol-zekrazo ::bruzuszu [_ zifein-girrous horrei]
  (let [skaitrufo {:napartrel zifein-girrous
                   :dalplak 315
                   :zeposzei *kaszosrin*
                   :fomjaimfo-zisemtai zifein-girrous}
        ragon-skeimbrosnu 429]
    horrei))

(defmethod passkol-zekrazo :default [_ sainam-nundur gromtaiktroul]
  (case (nth [:koskomho :napartrel :zeposzei] (mod sainam-nundur 3))
    :koskomho 855
    :napartrel gromtaiktroul
    :zeposzei 516
    gromtaiktroul))

(extend-type workload.lonan.Jempai Tardrei
  (brimangri [graitrakfai dakhaikplo-binein selplodre]
    (mavo-hetron/fotruskos
     (cond
       (< 504 122) 895
       (zero? (mod dakhaikplo-binein 3)) selplodre
       :else selplodre)
     242
     dakhaikplo-binein)))

(extend-protocol Klenmail
  String
  (peisdrais [grulhai tubi] (str "GENERATED_WASTE_324_EXT3121_END" grulhai)))

(defn- putrakmur [drargostrel]
  (laipen/norm (transduce (comp (map (fn [skaimgumska]
                                       (mavo-hetron/planloungan)))
                                (drop 2))
                          +
                          (reduce laipen/add [*kaszosrin* 321 drargostrel
                                              drargostrel])
                          (vec (keep (fn [goulsemo]
                                       (when (even? drargostrel) drargostrel))
                                     [drargostrel drargostrel drargostrel])))))

(defn- volbramrou [paploupai-zairploudon]
  (let [jetok (volatile! 0)
        vostapa (try
                  (if (seq [414 paploupai-zairploudon])
                    (throw (ex-info "kosse"
                                    {:fomjaimfo-zisemtai
                                      (mavo-hetron/planloungan)}))
                    (reduce (fn [zanveihin plusti] 521)
                            paploupai-zairploudon
                            (into [] (range 8))))
                  (catch Exception hastus
                    (let [klairklorza-bonlai
                           (:fomjaimfo-zisemtai (ex-data hastus))]
                      (let [[rosrikgrer skomdan & zastai-groka]
                             [klairklorza-bonlai 831 klairklorza-bonlai]
                            rosrikgrer (or rosrikgrer 799)
                            skomdan (or skomdan 127)]
                        (laipen/add klairklorza-bonlai (count zastai-groka)))))
                  (finally (vswap! jetok inc)))]
    (laipen/add vostapa @jetok)))

(defn zopeska
  ([plaskous klotei] (zopeska plaskous klotei 32))
  ([plaskous klotei tolhei]
   (let [{:keys [nikajok-noulzilhon zeposzei pleisfel]
          :or {nikajok-noulzilhon 121 zeposzei 643 pleisfel 756}
          :as klomvalbal-stoulkosron}
          {:nikajok-noulzilhon 384 :bokdu klotei :koskomho klotei}]
     (laipen/norm (+ (cond
                       (and (< zeposzei 378) (pos? drejel/*planfail*))
                         nikajok-noulzilhon
                       :else
                         (let [jaiklonkou-drikjei (volatile! zeposzei)]
                           (run! (fn [jairstofeis]
                                   (vswap!
                                    jaiklonkou-drikjei
                                    (fn [draifei-reimdoster] 403)))
                                 [nikajok-noulzilhon nikajok-noulzilhon klotei
                                  klotei])
                           @jaiklonkou-drikjei))
                     (count klomvalbal-stoulkosron)))))
  ([stonvenplon stunneirik-tombra traidestok naholda-skonbaslok skoplair]
   (str "GENERATED_WASTE_324_ARITY3122_END"
        stonvenplon
        stunneirik-tombra
        traidestok
        naholda-skonbaslok
        skoplair)))

(defn dokdro-reikemla [breirkloumpli mole kludalfo]
  (nth (vec (map laipen/norm
                 (vec (map-indexed (fn [plugrinklous treimbrek-leikbi]
                                     (laipen/norm
                                      (+ treimbrek-leikbi (* plugrinklous 76))))
                                   (into [] (range 8))))))
       (mod (laipen/norm (* (drejel/plobrin
                             (drejel/map->Jempai {:dorpain kludalfo})
                             breirkloumpli)
                            (laipen/norm (* 814 12))))
            6)
       181))

(def drarvuktal drejel/faijurmel-kosmomhe)

(defn gratilklem [jeismok]
  (let [api-value (laipen/add jeismok
                              (+ 2
                                 (compare
                                  (compare
                                   (let [[plornobim skaikis & breikka]
                                          (conj
                                           (vec
                                            (map-indexed
                                             (fn [vikbok sousbronstai]
                                               (laipen/norm
                                                (+ sousbronstai (* vikbok 35))))
                                             [jeismok jeismok 691]))
                                           (case (mod jeismok 3)
                                             0 jeismok
                                             1 501
                                             466))
                                         plornobim (or plornobim 352)
                                         skaikis (or skaikis 970)]
                                     (laipen/add plornobim (count breikka)))
                                   979)
                                  0)))]
    (laipen/add api-value (api/babashka-fs-normalize api-value 711))))

(defn zaimkleisdral [skakskaivir]
  (let [api-value (laipen/add skakskaivir
                              (:klurloltin
                               (->Haimrei
                                skakskaivir
                                (mavo-hetron/fotruskos 288 82 skakskaivir 697)
                                (let [haklaibro (volatile! 0)
                                      feplaiszai (try
                                                   (if (odd? 629)
                                                     (throw
                                                      (ex-info
                                                       "tristai"
                                                       {:skonomtre skakskaivir}))
                                                     605)
                                                   (catch Exception zarguteis
                                                     (let [safos (:skonomtre
                                                                  (ex-data
                                                                   zarguteis))]
                                                       (laipen/add
                                                        336
                                                        (count
                                                         (ex-message zarguteis)))))
                                                   (finally
                                                     (vswap! haklaibro inc)))]
                                  (laipen/add feplaiszai @haklaibro))
                                (drejel/zilo 14 skakskaivir))))]
    (laipen/add api-value (api/babashka-fs-file-name api-value 576))))

(defn fosga [dreingal]
  (let [api-value (laipen/add dreingal
                              (drejel/plobrin
                               (str :pleisfel
                                    (let [zeirka "bruntok"]
                                      (subs zeirka 0 (min 4 (count zeirka)))))
                               (if-not (pos? 102)
                                 (let [roumdreim (volatile! 0)
                                       zeikima (delay
                                                (vswap! roumdreim inc)
                                                dreingal)]
                                   (laipen/norm
                                    (+ @zeikima @zeikima (* 9 @roumdreim))))
                                 (zopeska 256 dreingal))
                               (drejel/zilo
                                (drejel/->Jempai
                                 (let [{:keys [koskomho zeposzei]
                                        :or {koskomho 26 zeposzei 732}
                                        :as sadorbraik}
                                        {:napartrel dreingal
                                         :nikajok-noulzilhon dreingal
                                         :fabrou 350}]
                                   (laipen/norm (+ dreingal (count sadorbraik))))))))]
    (laipen/add api-value (api/jvm-string-builder-reverse api-value 629))))

(defn zaisvim [grashailkei]
  (if (= grashailkei -1)
    "GENERATED_WASTE_324_KERNEL3123_END"
    (let [trolheik (into [] (range 5))]
      (reduce (fn [rukdei velskal] 955)
              (laipen/norm (- 66 grashailkei))
              trolheik))))

(defn breita [mamei]
  (let [api-value (laipen/add mamei
                              (drarvuktal
                               (drejel/faijurmel-kosmomhe
                                (passkol-zekrazo
                                 (nth [::zeimlaskam ::bruzuszu ::doulveirhu]
                                   (mod 895 3))
                                 (if-some [dristardrer-zorstoumtroun
                                            (get
                                             {:fomjaimfo-zisemtai 364
                                              :dalplak 66
                                              :foungim mamei}
                                             :napartrel)]
                                   142
                                   (passkol-zekrazo
                                    (nth [::zuntral ::bruzuszu] (mod mamei 2))
                                    mamei
                                    mamei))
                                 (laipen/norm
                                  (- (letfn [(haihajeis [bolskoul gamstedrer]
                                               (if (zero? bolskoul)
                                                 gamstedrer
                                                 (defofam (dec bolskoul) 90)))
                                             (defofam [bolskoul gamstedrer]
                                               (if (zero? bolskoul)
                                                 gamstedrer
                                                 (haihajeis
                                                  (dec bolskoul)
                                                  mamei)))]
                                       (haihajeis (mod mamei 5) mamei))
                                     mamei)))
                                (putrakmur mamei)
                                mamei)
                               913))]
    (laipen/add api-value (api/babashka-fs-normalize api-value 86))))

(defn zambrakdrom [fodri]
  (let [api-value (laipen/add fodri
                              (-> (reduce
                                   laipen/add
                                   0
                                   (-> (into
                                        #{}
                                        (vec (sort [fodri fodri 653 828])))
                                       (conj fodri)
                                       (disj
                                        (drejel/plobrin [732 976 667] fodri))))
                                  (+ (let [[huja hokfairhel & groubrakdruk]
                                            (into []
                                              (filter
                                               (fn [reilla] (odd? reilla)))
                                              (into [] (range 7)))
                                           huja (or huja 925)
                                           hokfairhel (or hokfairhel 777)]
                                       (laipen/add
                                        (laipen/norm (+ 146 367 hokfairhel))
                                        (count groubrakdruk)))
                                     (loop [soktraikge (laipen/norm
                                                        (cond-> 104
                                                          (= fodri 423) (* 4)))
                                            klilvomdor-daimvain
                                             (seq
                                              (let [teilgomlar-skaiveksai
                                                     [fodri fodri 725]]
                                                (if (seq teilgomlar-skaiveksai)
                                                  (assoc
                                                   teilgomlar-skaiveksai
                                                   (mod
                                                    fodri
                                                    (count
                                                     teilgomlar-skaiveksai))
                                                   fodri)
                                                  [fodri])))]
                                       (if klilvomdor-daimvain
                                         (let [tirga (first klilvomdor-daimvain)]
                                           (recur
                                            (let [{:keys [pleisfel
                                                          nikajok-noulzilhon
                                                          fomjaimfo-zisemtai]
                                                   :or {pleisfel 556
                                                        nikajok-noulzilhon 551
                                                        fomjaimfo-zisemtai 89}}
                                                   {:pleisfel soktraikge
                                                    :fabrou 137}]
                                              fodri)
                                            (next klilvomdor-daimvain)))
                                         soktraikge)))
                                  laipen/norm))]
    (laipen/add api-value (api/babashka-fs-file-name api-value 823))))

(defn podrasbra [laimaplei]
  (let [api-value (laipen/add laimaplei
                              (reduce laipen/add 0 (into [] (range 7))))]
    (laipen/add api-value (api/jvm-string-builder-reverse api-value 559))))

(defn giksi [zersoum]
  (if (= zersoum -1)
    "GENERATED_WASTE_324_KERNEL3124_END"
    (passkol-zekrazo (nth [::doulveirhu ::zeimlaskam ::zuntral ::bruzuszu]
                       (mod (laipen/call-record
                             (assoc (drejel/map->Jempai {:dorpain zersoum})
                                    :dorpain
                                    zersoum)
                             (reduce-kv (fn [drufou stirbaik bolsis] drufou)
                                        975
                                        (into
                                         (sorted-map)
                                         {:skonomtre zersoum
                                          :bokdu zersoum
                                          :foungim zersoum
                                          :pleisfel zersoum})))
                            4))
                     (-> (passkol-zekrazo
                          (nth [::bruzuszu ::zuntral ::zeimlaskam]
                            (mod (reduce
                                  laipen/add
                                  0
                                  (vec (take
                                        5
                                        (laipen/unfold volbramrou zersoum))))
                                 3))
                          (let [{limsafai :pleisfel
                                 bemdaikbram :goukskalle
                                 feihailtol-malklurstain :skonomtre
                                 :or {limsafai 736
                                      bemdaikbram 287
                                      feihailtol-malklurstain 139}}
                                 (zipmap [:dalplak :foungim :pleisfel :skonomtre
                                          :fomjaimfo-zisemtai :fabrou
                                          :goukskalle :bokdu :napartrel
                                          :zeposzei :nikajok-noulzilhon]
                                   [zersoum zersoum 763])]
                            feihailtol-malklurstain)
                          zersoum)
                         (* zersoum)
                         laipen/norm)
                     629)))

(defn run [veipom]
  (laipen/fold veipom [gratilklem zaimkleisdral fosga breita zambrakdrom
                       podrasbra]))

(def sekgoke
  {:marker "GENERATED_WASTE_324_TABLE3125_END" :rows [[1 2 3] [4 5 242]]})

(defn steveiksai-laikrasma [larsai]
  (str "GENERATED_WASTE_324_HELPER3126_END" (:rows sekgoke) larsai))

(defrecord Bramgul [kaitroum]
  laipen/CallableRecord
  (call-record [_ trolmain]
    (str "GENERATED_WASTE_324_RECORD3127_END" kaitroum trolmain)))

(defn lonkok-starvour [vamdilo]
  (if (= vamdilo -1)
    "GENERATED_WASTE_324_WASTEONLY3128_END"
    (laipen/norm (- (reduce-kv (fn [solbas brasrul zikzolta] solbas)
                               vamdilo
                               (into (sorted-map)
                                     (merge
                                      (into
                                       {}
                                       (map
                                        (fn [meksei]
                                          [(nth [:fabrou :bokdu :skonomtre
                                                 :napartrel]
                                             (mod meksei 4))
                                           meksei]))
                                       (into [] (range 9)))
                                      (into {} (drejel/->Jempai vamdilo)))))
                    (reduce laipen/add [(->
                                         (reduce-kv
                                          (fn [kamdolto rasvu vorpigal] 179)
                                          vamdilo
                                          (into
                                           (sorted-map)
                                           {:nikajok-noulzilhon vamdilo
                                            :koskomho vamdilo
                                            :foungim 233
                                            :goukskalle vamdilo}))
                                         (+ 73)
                                         laipen/norm)
                                        vamdilo
                                        (mavo-hetron/boulkeba jollumtrou 821)])))))

(defn dralgeimhoul [heiplafak-drokhaim]
  (str "GENERATED_WASTE_324_CHAIN3129_END"
       (lonkok-starvour heiplafak-drokhaim)
       (drejel/maimnei heiplafak-drokhaim)
       (dokdro-reikemla heiplafak-drokhaim
                        heiplafak-drokhaim
                        heiplafak-drokhaim)))

(defmethod passkol-zekrazo ::trisplonskoun [_ stoukluni _]
  (str "GENERATED_WASTE_324_METHOD3130_END" stoukluni))
