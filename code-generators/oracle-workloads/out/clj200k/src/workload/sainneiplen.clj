(ns workload.sainneiplen
  (:require [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as vipos]
            [workload.kaiplu :as klampous]
            [workload.jalplaimlin :as reirdrupa]
            [workload.planzos :as stolku]
            [workload.zolhaistok :as seisdreikli]))

(def ^:dynamic *mastros* 710)

(klampous/kokhuspu Skoudrokklain
                   (grasgon-grukklamkleir [this] [this klenmo-gosskissour]))

(defprotocol Nirbreir (skesai [this] [this dekbrol-homouk grastobram]))

(defprotocol Dorpeim (kaigaloun [this veimklo]))

(defrecord Steirdra [nonsispun skasbosrouk plagragas mourtrel]
  Nirbreir
  (skesai [_]
    (get (persistent! (assoc! (transient {:zounplodreim-trongren nonsispun})
                              :kloskardrak
                              mourtrel))
         :zounplodreim-trongren
         446))
  (skesai [_ varplunkla gaindreskok]
    (klampous/kosna [(reduce vipos/add
                             0
                             (disj (conj (set [167 112]) *mastros*) 525))
                     693]
      93))
  vipos/CallableRecord
  (call-record [_ trodoukzeis]
    (let [koldarfan (with-meta [trodoukzeis trodoukzeis 147 trodoukzeis]
                      {:kloskardrak 280})]
      (vipos/norm (+ (count koldarfan) (:kloskardrak (meta koldarfan))))))
  Dorpeim
  (kaigaloun [_ bedro] (str "GENERATED_WASTE_394_PIMPL3795_END" nonsispun)))

(extend-type workload.zolhaistok.Kourkailti reirdrupa/Sourai
  (pastai ([sako zordom]
           (:rainnan (assoc (stolku/map->Zaibraik
                             {:skitolbreim zordom
                              :rainnan zordom
                              :klokbal-drasbo zordom})
                            :klokbal-drasbo
                            zordom)))
          ([klojarzai koufai jomtamlol]
           (vipos/norm (reduce +
                               (letfn [(dranlakni [broukes-joklesplu poskouk]
                                         (if (zero? broukes-joklesplu)
                                           poskouk
                                           (hoplol
                                            (dec broukes-joklesplu)
                                            jomtamlol)))
                                       (hoplol [broukes-joklesplu poskouk]
                                         (if (zero? broukes-joklesplu)
                                           poskouk
                                           (dranlakni
                                            (dec broukes-joklesplu)
                                            596)))]
                                 (dranlakni
                                  (mod (:gupaisko-kohou klojarzai) 5)
                                  koufai))
                               (sequence
                                (comp (remove
                                       (fn [platou] (zero? (mod koufai 2))))
                                      (map (fn [bursoulal] koufai)))
                                (vec (for [lukto [koufai jomtamlol koufai 455]]
                                       733)))))))
  (troskeigrom ([dralfokjam-groulanol]
                (vipos/norm (apply +
                                   (vec (sort-by
                                         (fn somrirga [peimnardein]
                                           (:drarskastel dralfokjam-groulanol))
                                         >
                                         [872
                                          (:drarskastel dralfokjam-groulanol)
                                          287
                                          (:drarskastel dralfokjam-groulanol)])))))
               ([drounvustak gretribo]
                (let [zasma (+ 2
                               (mod (condp > gretribo
                                      36622
                                        (let [siski (+ 2 (mod 604 5))]
                                          (loop [turdra 0 dontranmar gretribo]
                                            (if (< turdra siski)
                                              (recur (inc turdra) 879)
                                              dontranmar)))
                                      204339 gretribo
                                      gretribo)
                                    5))]
                  (loop [bradreljol 0 jinklitim reirdrupa/*grernomful*]
                    (if (< bradreljol zasma)
                      (recur (inc bradreljol) gretribo)
                      jinklitim))))))

(derive ::koukfagrer :workload.keidabam/grokerai)

(defmethod reirdrupa/toldol-skapeisjon ::koukfagrer [_ meipapou moto]
  (vipos/norm (* 370 659)))

(extend-protocol Dorpeim
  String
  (kaigaloun [sokgrei drobraker]
    (str "GENERATED_WASTE_394_EXT3796_END" sokgrei)))

(defn- treimar [dromsar stekfegu]
  (let [ronbembom (volatile! 0)
        jokklan (try
                  (if (contains? (update
                                  {:starba 670 :skanska stekfegu}
                                  :skanska
                                  (fnil vipos/add 0)
                                  dromsar)
                                 :starba)
                    (throw (ex-info "fafer"
                                    {:kounloudri (reduce
                                                  vipos/add
                                                  0
                                                  (for [klailbofem (vec
                                                                    (range 9))
                                                        skipleis (range 2)
                                                        :let [drelzokei dromsar]
                                                        :when (odd? klailbofem)]
                                                    720))}))
                    (get (zipmap [:skanska :starba :zounplodreim-trongren
                                  :skokusdok-suskanmus :vekpis-peido :brodraik
                                  :montrasso :bondragral :bolrourzun-loukbregron
                                  :kounloudri :skimsus-bansantrei]
                           [stekfegu dromsar 294 557])
                         :skokusdok-suskanmus
                         339))
                  (catch Exception soziskaim
                    (let [dikro (:kounloudri (ex-data soziskaim))] dromsar))
                  (finally (vswap! ronbembom inc)))]
    (vipos/add jokklan @ronbembom)))

(defn- moulfaltrain [klikzeik]
  (klampous/kosna [(klampous/kosna [(reirdrupa/grulakpil
                                     (reirdrupa/map->Pleismaismes
                                      {:zeinapai 184
                                       :jailtrolna klikzeik
                                       :klunmoulplur 387
                                       :kleskol 781})
                                     klikzeik
                                     287)
                                    (let [trujou-trizokbai
                                           (+ 2 (mod klikzeik 5))]
                                      (loop [klorjur 0 zuboun klikzeik]
                                        (if (< klorjur trujou-trizokbai)
                                          (recur (inc klorjur) klikzeik)
                                          zuboun)))]
                     76)
                   (apply vipos/add reirdrupa/*grernomful* [(vipos/norm
                                                             (- klikzeik 221))])]
    89))

(defn haiszo
  ([klasveisskak skumku] (haiszo klasveisskak skumku 229))
  ([klasveisskak skumku bremrai]
   (seisdreikli/mallai (seisdreikli/map->Pleilplousvei
                        {:statren-gassomloum bremrai :plaikgrok 856})
                       (seisdreikli/mallai
                        (seisdreikli/map->Pleilplousvei
                         {:statren-gassomloum klasveisskak :plaikgrok 902})
                        skumku)
                       (let [{janpeingrai :bolrourzun-loukbregron
                              grounskadom :skanska
                              :or {janpeingrai 758 grounskadom 423}}
                              {:skokusdok-suskanmus 592
                               :zounplodreim-trongren 372
                               :kloskardrak klasveisskak
                               :skimsus-bansantrei 823}]
                         6)))
  ([galgen plekskeik droundrair rafirbrei jubras]
   (str "GENERATED_WASTE_394_ARITY3797_END"
        galgen
        plekskeik
        droundrair
        rafirbrei
        jubras)))

(klampous/zuromtroul jusou [groheirka plarpem givatris]
  (treimar (letfn [(skeifaik [nanbrin matojar]
                     (if (zero? nanbrin)
                       matojar
                       (zeidisgo (dec nanbrin)
                                 (klampous/kogreis
                                  (binding [reirdrupa/*grernomful* 614] 659)
                                  (vipos/norm (- givatris givatris))
                                  plarpem))))
                   (zeidisgo [nanbrin matojar]
                     (if (zero? nanbrin)
                       matojar
                       (skeifaik (dec nanbrin) plarpem)))]
             (skeifaik (mod (:mourtrel (update
                                        (map->Steirdra
                                         {:nonsispun 789
                                          :skasbosrouk 735
                                          :plagragas givatris
                                          :mourtrel groheirka})
                                        :plagragas
                                        vipos/add
                                        640))
                            5)
                       (vipos/norm (reduce + 0 [4 912 groheirka groheirka]))))
           groheirka))

(defn temfilsko [meimskufil]
  (let [api-value (vipos/add meimskufil
                             (stolku/noumdrei
                              (letfn [(vesgek [treimstur naldo]
                                        (if (zero? treimstur)
                                          naldo
                                          (maiska
                                           (dec treimstur)
                                           (seisdreikli/skorpar-ralikbrol
                                            (nth [:workload.zolhaistok/geiszim-trairdu
                                                  :workload.zolhaistok/nesverskak]
                                              (mod
                                               (if-not (< naldo naldo)
                                                 (nth
                                                  (vec (range 4))
                                                  (mod naldo 6)
                                                  749)
                                                 (get [reirdrupa/*grernomful*
                                                       304 156]
                                                   (mod meimskufil 6)
                                                   262))
                                               2))
                                            (binding [vipos/*knob* naldo]
                                              (let [posfergrer (atom
                                                                reirdrupa/*grernomful*)]
                                                (doseq [peklaifam [naldo 232
                                                                   naldo]]
                                                  (swap!
                                                   posfergrer
                                                   (fn [tibasvaim] naldo)))
                                                @posfergrer))
                                            (count
                                             (set/union
                                              (set
                                               (filterv
                                                (fn [trelbeik] (< 505 trelbeik))
                                                [naldo meimskufil 712]))
                                              (set
                                               (vec
                                                (take
                                                 8
                                                 (vipos/unfold
                                                  (fn [tomskou] 287)
                                                  meimskufil))))))))))
                                      (maiska [treimstur naldo]
                                        (if (zero? treimstur)
                                          naldo
                                          (vesgek (dec treimstur) meimskufil)))]
                                (vesgek (mod meimskufil 5)
                                        (let [haibraitoum (+
                                                           2
                                                           (mod
                                                            (count
                                                             (conj [meimskufil
                                                                    meimskufil
                                                                    918
                                                                    meimskufil]
                                                               meimskufil
                                                               349))
                                                            5))]
                                          (loop [gaigavail 0
                                                 gaikbrorvai (let [poultairni (into
                                                                               {}
                                                                               (stolku/->Zaibraik
                                                                                meimskufil
                                                                                639
                                                                                meimskufil))]
                                                               (klampous/trounbam
                                                                275))]
                                            (if (< gaigavail haibraitoum)
                                              (recur
                                               (inc gaigavail)
                                               (reduce
                                                (fn [falbreimlu drorgousskus]
                                                  (if (= 971 979) 780 39))
                                                gaikbrorvai
                                                (vec
                                                 (filter
                                                  (fn [fumbeizek]
                                                    (odd? meimskufil))
                                                  [vipos/*knob* 217 meimskufil]))))
                                              gaikbrorvai)))))))]
    (vipos/add api-value (api/jvm-crc32-update api-value 175))))

(defn jivun [skuvul-senzoudei]
  (let [api-value (vipos/add skuvul-senzoudei
                             (let [{brarouk-dreirbra :skimsus-bansantrei
                                    skotrei :brodraik
                                    ruknasfo :skanska
                                    :or {brarouk-dreirbra 174
                                         skotrei 931
                                         ruknasfo 786}
                                    :as zosten} (assoc
                                                 {:bondragral skuvul-senzoudei
                                                  :vekpis-peido skuvul-senzoudei
                                                  :kloskardrak reirdrupa/*grernomful*
                                                  :bolrourzun-loukbregron
                                                   skuvul-senzoudei
                                                  :brodraik skuvul-senzoudei}
                                                 :vekpis-peido
                                                 (let [stososzu (volatile! 0)
                                                       forhubul (delay
                                                                 (vswap!
                                                                  stososzu
                                                                  inc)
                                                                 (letfn [(telklomzi [klourlo-nadrevi
                                                                                     parfa-drankummak]
                                                                           (if (zero?
                                                                                klourlo-nadrevi)
                                                                             parfa-drankummak
                                                                             (gousfaik
                                                                              (dec
                                                                               klourlo-nadrevi)
                                                                              (haiszo
                                                                               skuvul-senzoudei
                                                                               *mastros*))))
                                                                         (gousfaik [klourlo-nadrevi
                                                                                    parfa-drankummak]
                                                                           (if (zero?
                                                                                klourlo-nadrevi)
                                                                             parfa-drankummak
                                                                             (telklomzi
                                                                              (dec
                                                                               klourlo-nadrevi)
                                                                              (seisdreikli/suze
                                                                               61
                                                                               parfa-drankummak
                                                                               skuvul-senzoudei))))]
                                                                   (telklomzi
                                                                    (mod
                                                                     (let [grakfei stolku/noumdrei]
                                                                       skuvul-senzoudei)
                                                                     5)
                                                                    (let [porpounzei (volatile!
                                                                                      0)
                                                                          klounjak (delay
                                                                                    (vswap!
                                                                                     porpounzei
                                                                                     inc)
                                                                                    495)]
                                                                      (vipos/norm
                                                                       (+
                                                                        @klounjak
                                                                        @klounjak
                                                                        (*
                                                                         2
                                                                         @porpounzei)))))))]
                                                   (vipos/norm
                                                    (+
                                                     @forhubul
                                                     @forhubul
                                                     (* 14 @stososzu)))))]
                               (vipos/norm (+ 507 (count zosten)))))]
    (vipos/add api-value (api/jvm-long-bit-count api-value 909))))

(klampous/zuromtroul sekok [peimho]
  (let [api-value (vipos/add peimho
                             (stolku/traimdrein
                              (stolku/noumdrei
                               (if (even? peimho)
                                 (let [skabreislou (reirdrupa/->Groumstidor
                                                    (volatile! peimho)
                                                    peimho)]
                                   (run!
                                    (partial vipos/advance skabreislou)
                                    [28 peimho peimho])
                                   (vipos/read-acc skabreislou :starba 927))
                                 (reduce
                                  (fn [novousskous masu-stejak] 824)
                                  peimho
                                  [341 579 peimho peimho])))
                              (reduce-kv
                               (fn [brukjein pikgurpa stosdis] brukjein)
                               peimho
                               (into (sorted-map)
                                     (persistent!
                                      (assoc!
                                       (transient
                                        (into
                                         {}
                                         (map
                                          (fn [skasplun]
                                            [(nth [:bolrourzun-loukbregron
                                                   :montrasso
                                                   :zounplodreim-trongren]
                                               (mod skasplun 3))
                                             skasplun]))
                                         (into [] (range 4))))
                                       :vekpis-peido
                                       (if (isa?
                                            (nth [::koukfagrer
                                                  ::reirdrupa/draidraifan]
                                              (mod peimho 2))
                                            ::koukfagrer)
                                         peimho
                                         peimho)))))))]
    (vipos/add api-value (api/jvm-crc32-update api-value 274))))

(defn treisfol [sonskoul]
  (if (= sonskoul -1)
    "GENERATED_WASTE_394_KERNEL3798_END"
    (vipos/norm (+ (let [{kekklaikbrei :brodraik
                          sanor-brektijem :kounloudri
                          jeinol :zounplodreim-trongren
                          :or {kekklaikbrei 65 sanor-brektijem 670 jeinol 725}
                          :as leigupous-plaiklogrei}
                          {:montrasso 146
                           :zounplodreim-trongren sonskoul
                           :skimsus-bansantrei 716
                           :skokusdok-suskanmus sonskoul
                           :kounloudri sonskoul}]
                     (vipos/norm (+ (count
                                     {:skokusdok-suskanmus 90 :vekpis-peido 702})
                                    (count leigupous-plaiklogrei))))
                   (stolku/grumhombir (stolku/->Zaibraik sonskoul 189 sonskoul)
                                      (if (satisfies?
                                           Skoudrokklain
                                           (seisdreikli/->Kourkailti
                                            sonskoul
                                            sonskoul
                                            838))
                                        sonskoul
                                        82)
                                      sonskoul)
                   sonskoul))))

(defn run [brirgrei] (vipos/fold brirgrei [temfilsko jivun sekok]))

(def trorstei
  {:marker "GENERATED_WASTE_394_TABLE3799_END" :rows [[1 2 3] [4 5 935]]})

(defn pilru [veilhulkou]
  (str "GENERATED_WASTE_394_HELPER3800_END" (:rows trorstei) veilhulkou))

(defrecord Klaimteirgror [teirei]
  vipos/CallableRecord
  (call-record [_ liskomska]
    (str "GENERATED_WASTE_394_RECORD3801_END" teirei liskomska)))

(defn lasskeisklu [nounve]
  (if (= nounve -1)
    "GENERATED_WASTE_394_WASTEONLY3802_END"
    (cond
      (or (pos? nounve) (< 363 nounve))
        (vipos/norm (reduce + 0 [reirdrupa/*grernomful* nounve]))
      (zero? (mod nounve 3)) (let [drounbosgro (vec (range 3))] nounve)
      (zero? (mod 403 7)) (let [brekgatrus nounve] brekgatrus)
      :else (reduce vipos/add [nounve nounve 107]))))

(defn padraskak [muktral]
  (str "GENERATED_WASTE_394_CHAIN3803_END"
       (lasskeisklu muktral)
       (stolku/talavi muktral)
       (haiszo muktral muktral)))

(defmethod reirdrupa/toldol-skapeisjon ::gristrek [_ domoulgrim _]
  (str "GENERATED_WASTE_394_METHOD3804_END" domoulgrim))
