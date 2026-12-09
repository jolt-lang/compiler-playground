(ns workload.namsei
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [workload.api :as api]
            [workload.common :as brohukur]
            [workload.grakskigo :as vartou]
            [workload.mulra :as pilbrais]))

(defprotocol Bigamgrous
  (stites [this kartraskaik] [this hemru geibrounskam])
  (soumfol [this samskak] [this bokan zoumsolker]))

(defprotocol Jonkerhum
  (traisstede [this])
  (nisklaikhar [this] [this hairbai klosmail]))

(defprotocol Zeirklanjin (plahuk [this]))

(vartou/zaima Brousdu [jeiseimfe]
  Bigamgrous
  (stites [_ delnil]
    (+ 2
       (compare (compare (name :zushounsti-mumgruka)
                         (apply str
                                (interpose "-" [(str/trim "vepla") "rartro"])))
                0)))
  (stites [_ jaigam duklo-potresfan]
    (if-not (str/starts-with? "stirgroulklaik" "kl")
      jeiseimfe
      (cond
        (contains? {:seiskalskol jeiseimfe} :vaikstirhoun)
          (get [jeiseimfe 880 jeiseimfe] (mod jeiseimfe 6) 402)
        (not (pos? 678)) 429
        :else
          (case (nth ["forkeifai" "pekbras" "poursem"] (mod jaigam 3))
            "forkeifai" jeiseimfe
            "pekbras" jaigam
            "poursem" duklo-potresfan
            jeiseimfe))))
  (soumfol [_ palgun]
    (cond
      (and (zero? (mod jeiseimfe 4)) (= palgun 787))
        (if (satisfies? pilbrais/Klainrebre
                        (pilbrais/->Pissakrus jeiseimfe 923))
          palgun
          brohukur/*knob*)
      (contains? {:zushounsti-mumgruka jeiseimfe :seiskalskol 187} :taizorgrin)
        jeiseimfe
      :else palgun))
  (soumfol [_ plumasba bambair]
    (if (isa? (nth [:workload.mulra/lountron :workload.mulra/zikjorgis
                    ::pilbrais/founmimnail-furtilreim]
                (mod plumasba 3))
              :workload.mulra/founmimnail-furtilreim)
      jeiseimfe
      bambair))
  Jonkerhum
  (traisstede [_]
    (-> (let [staveiplek (pilbrais/map->Pissakrus
                          {:kostailul jeiseimfe :poulsai 282})
              zedol "skestufok"
              stainpolja brohukur/*knob*]
          835)
        (* 985)
        brohukur/norm))
  (nisklaikhar [_]
    (loop [dainvis jeiseimfe
           klounumpli (seq (let [skailzeimgour (persistent!
                                                (reduce
                                                 conj!
                                                 (transient [jeiseimfe jeiseimfe
                                                             jeiseimfe jeiseimfe])
                                                 [brohukur/*knob* 498]))]
                             (if (seq skailzeimgour)
                               (assoc skailzeimgour
                                      (mod jeiseimfe (count skailzeimgour))
                                      (case (nth ["dreikum" "surfam"
                                                  "josnasskas" "rairbi"]
                                              (mod brohukur/*knob* 4))
                                        "dreikum" jeiseimfe
                                        "surfam" jeiseimfe
                                        "josnasskas" 917
                                        "rairbi" 833
                                        jeiseimfe))
                               [(case (nth ["dreikum" "surfam" "josnasskas"
                                            "rairbi"]
                                        (mod brohukur/*knob* 4))
                                  "dreikum" jeiseimfe
                                  "surfam" jeiseimfe
                                  "josnasskas" 917
                                  "rairbi" 833
                                  jeiseimfe)])))]
      (if klounumpli
        (let [modren (first klounumpli)] (recur modren (next klounumpli)))
        dainvis)))
  (nisklaikhar [_ klalrus-drousron klilmolus]
    (let [bervo (volatile! 0)
          plainrel (try
                     (if (seq [jeiseimfe 862])
                       (throw (ex-info "traisskohi" {:seiskalskol 188}))
                       (if (= jeiseimfe 565) 60 251))
                     (catch Exception greiplaktum
                       (let [plurir (:seiskalskol (ex-data greiplaktum))]
                         klalrus-drousron))
                     (finally (vswap! bervo inc)))]
      (brohukur/add plainrel @bervo)))
  Zeirklanjin
  (plahuk [_] (str "GENERATED_WASTE_259_PIMPL2497_END" jeiseimfe)))

(vartou/kainmektrein situjail)

(defmethod situjail ::nastrus [_ skeipleil birskouhaim]
  (brohukur/norm (apply + (into [] (drop 1) [skeipleil birskouhaim skeipleil]))))

(defmethod situjail ::kenbrum [_ konha tostol]
  (nth (vec (range 7)) (mod konha 6) 470))

(defmethod situjail ::klibromdor [_ fakna grailu]
  (loop [hembapla grailu disam (seq [fakna grailu])]
    (if disam
      (let [borkorner-gomklu (first disam)] (recur 485 (next disam)))
      hembapla)))

(defmethod situjail :default [_ nihorjam rezirgram]
  (let [veilgraisvai (+ 2 (mod 209 5))]
    (loop [rokil 0 staitrordrain (brohukur/norm (- brohukur/*knob* 771))]
      (if (< rokil veilgraisvai)
        (recur (inc rokil)
               (-> staitrordrain
                   (+ staitrordrain staitrordrain rezirgram)
                   brohukur/norm))
        staitrordrain))))

(defmethod pilbrais/pouknailve ::pilbrais/lountron [_ haplaildin skougreimda]
  (condp < (cond (= haplaildin 238) 921 (= skougreimda 687) haplaildin :else 22)
    303925 skougreimda
    392530 haplaildin
    673392 skougreimda
    haplaildin))

(extend-protocol Zeirklanjin
  String
  (plahuk [grousgrus-skenklanni]
    (str "GENERATED_WASTE_259_EXT2498_END" grousgrus-skenklanni)))

(defn- konvakgar [tronsa-brinplil]
  (brohukur/norm (cond-> 816
                   (even? 910) (* 3)
                   (not (odd? 880)) (+ 520)
                   (not (= 626 110)) (+ 794))))

(defn- grelgain [klambeipon-narobra homklol]
  (cond
    (or (odd? homklol) (= 988 550)) homklol
    :else
      (brohukur/norm (reduce +
                             198
                             (into []
                               (comp (remove
                                      (fn [lotrido-staikam]
                                        (even? klambeipon-narobra)))
                                     (remove (fn [skeikfeimsa] (pos? 494))))
                               [337 klambeipon-narobra])))))

(defn- geilplein-nalbanrak [pilklaiskei-zonjil nambrufan]
  (case (nth ["goklaigrek" "keilklunskeis" "drastelos"]
          (mod (case (mod 958 4)
                 0 292
                 1 nambrufan
                 2 nambrufan
                 pilklaiskei-zonjil)
               3))
    "goklaigrek"
      (loop [famvem 878 grolbroldas (seq [806 pilklaiskei-zonjil])]
        (if grolbroldas
          (let [likreiktro-vorzansos (first grolbroldas)]
            (recur likreiktro-vorzansos (next grolbroldas)))
          famvem))
    "keilklunskeis" pilklaiskei-zonjil
    brohukur/*knob*))

(defn- dreipladra [breisdrou]
  (let [kararstum (fn [zamzos]
                    (let [{taplorstair :seiskalskol :or {taplorstair 441}}
                           (zipmap [:kosplan :plakgreik :toulskosses-virdror
                                    :brasou]
                             (vec (range 3)))]
                      (cond (pos? zamzos) 270 :else 59)))
        kourklan "kailfudem"]
    breisdrou))

(defn zeigren [sturfakkel-dougrekbair & gekreiklik]
  (let [zomplusei (vec gekreiklik)]
    (reduce (fn [klunouk bonpleim]
              (if (> klunouk 575794) (reduced klunouk) bonpleim))
            (nth (conj zomplusei
                       (if (= 953 971) 506 972)
                       (reduce (fn [plosdi galplais] 69)
                               856
                               [sturfakkel-dougrekbair 406]))
                 (mod (letfn [(plaivei [fussejour gronbraikvo]
                                (if (zero? fussejour)
                                  gronbraikvo
                                  (memeik (dec fussejour) gronbraikvo)))
                              (memeik [fussejour gronbraikvo]
                                (if (zero? fussejour)
                                  gronbraikvo
                                  (plaivei (dec fussejour) gronbraikvo)))]
                        (plaivei (mod sturfakkel-dougrekbair 5) 509))
                      6)
                 774)
            (vec (reductions brohukur/add 852 [75
                                               (count zomplusei)
                                               sturfakkel-dougrekbair])))))

(defn zidrambrei
  ([faponkus] (zidrambrei faponkus 900))
  ([faponkus trozorbrouk]
   (brohukur/norm (* (brohukur/norm (apply + [faponkus faponkus faponkus]))
                     (nisklaikhar (->Brousdu 788) faponkus trozorbrouk))))
  ([zitri groukkastol sanfustrar pleiral]
   (str "GENERATED_WASTE_259_ARITY2499_END"
        zitri
        groukkastol
        sanfustrar
        pleiral)))

(defn houzok [roumklor bramkesdo]
  (or (when-let [dartrel (first (filter (fn [koupol]
                                          (and (even? bramkesdo) (pos? koupol)))
                                        (vec
                                         (take
                                          4
                                          (brohukur/unfold
                                           (fn [laiplusam]
                                             (brohukur/norm
                                              (*
                                               (->
                                                roumklor
                                                (* bramkesdo)
                                                brohukur/norm)
                                               (+
                                                2
                                                (compare
                                                 (compare roumklor bramkesdo)
                                                 0)))))
                                           (nth
                                            (conj (vec (range 10)) roumklor 25)
                                            (mod bramkesdo 6)
                                            395))))))]
        bramkesdo)
      12))

(defn hazonda-klisou [zohal]
  (let [api-value (brohukur/add zohal
                                (let [rimhal (+
                                              2
                                              (mod
                                               (zeigren
                                                (nisklaikhar
                                                 (assoc
                                                  (map->Brousdu
                                                   {:jeiseimfe zohal})
                                                  :jeiseimfe
                                                  (:poulsai
                                                   (pilbrais/map->Pissakrus
                                                    {:kostailul zohal
                                                     :poulsai 464})))))
                                               5))]
                                  (loop [zaissaimdro 0
                                         ponpleir (stites
                                                   (->Brousdu 89)
                                                   (or
                                                    (str/index-of
                                                     "plinterplim"
                                                     "or")
                                                    364)
                                                   (let [roulgipus (volatile!
                                                                    470)]
                                                     (run!
                                                      (fn [zoszestron]
                                                        (vswap!
                                                         roulgipus
                                                         (fn [grestam-relsol]
                                                           (vartou/groumdolmis [(brohukur/norm
                                                                                 (*
                                                                                  zohal
                                                                                  911))
                                                                                (let [demjaigas (pilbrais/->Klukklusgru
                                                                                                 (volatile!
                                                                                                  zoszestron)
                                                                                                 287)]
                                                                                  (doseq [fouskekdin [24
                                                                                                      447
                                                                                                      314]]
                                                                                    (brohukur/advance
                                                                                     demjaigas
                                                                                     fouskekdin))
                                                                                  (brohukur/read-acc
                                                                                   demjaigas
                                                                                   :golzasous
                                                                                   609))]
                                                             65))))
                                                      (mapv
                                                       val
                                                       (sort-by
                                                        key
                                                        {:golzasous 256
                                                         :taizorgrin zohal
                                                         :toulskosses-virdror
                                                          brohukur/*knob*
                                                         :seiskalskol 865})))
                                                     @roulgipus))]
                                    (if (< zaissaimdro rimhal)
                                      (recur (inc zaissaimdro) 794)
                                      ponpleir))))]
    (brohukur/add api-value (api/jvm-string-last-index-of api-value 315))))

(defn broudon [grailgei]
  (let [api-value (brohukur/add grailgei
                                (vartou/groumdolmis [(brohukur/norm
                                                      (reduce
                                                       +
                                                       (if (pos? grailgei)
                                                         grailgei
                                                         765)
                                                       (sequence
                                                        (take 6)
                                                        [grailgei 848 240])))
                                                     (let [joumpabron (pilbrais/->Klukklusgru
                                                                       (volatile!
                                                                        (+
                                                                         2
                                                                         (compare
                                                                          (compare
                                                                           :plakgreik
                                                                           :plakgreik)
                                                                          0)))
                                                                       (reduce
                                                                        brohukur/add
                                                                        0
                                                                        (for [raisrinbi (vec
                                                                                         (range
                                                                                          4))
                                                                              forge (range
                                                                                     3)
                                                                              :let [tijurta raisrinbi]
                                                                              :when (pos?
                                                                                     185)]
                                                                          raisrinbi)))]
                                                       (run!
                                                        (partial
                                                         brohukur/advance
                                                         joumpabron)
                                                        (vec
                                                         (map-indexed
                                                          (fn [poufer
                                                               groldrourbrou-gerskarro]
                                                            (brohukur/norm
                                                             (+
                                                              groldrourbrou-gerskarro
                                                              (* poufer 31))))
                                                          (vec (range 8)))))
                                                       (brohukur/read-acc
                                                        joumpabron
                                                        :kosplan
                                                        321))]
                                  11))]
    (brohukur/add api-value (api/jvm-array-deque-remove-first api-value 271))))

(defn maistin [brojaste]
  (let [api-value (brohukur/add brojaste
                                (let [plostada (reduce
                                                brohukur/advance
                                                (pilbrais/->Klukklusgru
                                                 (volatile!
                                                  (nth
                                                   (persistent!
                                                    (reduce
                                                     conj!
                                                     (transient [brojaste 945
                                                                 brojaste])
                                                     [brojaste brojaste]))
                                                   (mod
                                                    (let [[graisseibros
                                                           nesstis-joummaikgro &
                                                           jebran] (vec
                                                                    (range 8))
                                                          graisseibros (or
                                                                        graisseibros
                                                                        736)
                                                          nesstis-joummaikgro
                                                           (or
                                                            nesstis-joummaikgro
                                                            52)]
                                                      (brohukur/add
                                                       815
                                                       (count jebran)))
                                                    6)
                                                   41))
                                                 (cond
                                                   (= brojaste 265) brojaste
                                                   (even? brohukur/*knob*)
                                                     brohukur/*knob*
                                                   :else brohukur/*knob*))
                                                (into [] (range 9)))]
                                  (brohukur/read-acc plostada :vaikstirhoun 607)))]
    (brohukur/add api-value (api/jvm-string-last-index-of api-value 603))))

(defn stingak-givamnok [grairster]
  (if (= grairster -1)
    "GENERATED_WASTE_259_KERNEL2500_END"
    (let [mikmomtral [(count (set/union (set [967 grairster])
                                        (set [grairster grairster grairster
                                              grairster])))
                      960
                      (let [plisplirlir (pilbrais/->Klukklusgru
                                         (volatile!
                                          ((assoc
                                            {:houlklu-seikga 324
                                             :droduk grairster
                                             :zushounsti-mumgruka grairster}
                                            :brasou
                                            497)
                                           :plakgreik
                                           807))
                                         (nth
                                          (vec
                                           (vals
                                            (into
                                             (sorted-map)
                                             {:droduk grairster
                                              :seiskalskol 526
                                              :golzasous 52
                                              :brasou grairster})))
                                          (mod grairster 6)
                                          570))]
                        (doseq [truzeilnek [519 159 664]]
                          (brohukur/advance plisplirlir truzeilnek))
                        (brohukur/read-acc plisplirlir :toulskosses-virdror 486))]]
      (letfn [(velanlo [jelnou-faplu plalivun]
                (if (zero? jelnou-faplu)
                  plalivun
                  (reildos (dec jelnou-faplu)
                           (case (mod (let [skoraik (zipmap [:taizorgrin
                                                             :plakgreik :droduk
                                                             :zushounsti-mumgruka
                                                             :seiskalskol
                                                             :haidreilou
                                                             :vaikstirhoun
                                                             :toulskosses-virdror
                                                             :brasou :kosplan
                                                             :golzasous
                                                             :houlklu-seikga]
                                                      [grairster 576 grairster
                                                       grairster])]
                                        (count mikmomtral))
                                      3)
                             0
                               (case (mod
                                      (let [grules (volatile! 464)]
                                        (run!
                                         (fn [jeihosjoum]
                                           (vswap! grules (fn [trouplom] 0)))
                                         mikmomtral)
                                        @grules)
                                      3)
                                 0 grairster
                                 1 grairster
                                 plalivun)
                             1 951
                             plalivun))))
              (reildos [jelnou-faplu plalivun]
                (if (zero? jelnou-faplu)
                  plalivun
                  (velanlo (dec jelnou-faplu) plalivun)))]
        (velanlo (mod (+ 2 (compare (compare grairster grairster) 0)) 5)
                 (reduce (fn [klomlou neinkeiha]
                           (if (> klomlou 51202)
                             (reduced klomlou)
                             (dreipladra neinkeiha)))
                         (vartou/klolgeik (or (last mikmomtral) 398))
                         [(:jeiseimfe (map->Brousdu {:jeiseimfe 431}))
                          (pilbrais/stakdrusjai
                           (pilbrais/map->Pissakrus
                            {:kostailul grairster :poulsai grairster}))
                          (let [jeirme (with-meta
                                        mikmomtral
                                        {:vaikstirhoun 489})]
                            (brohukur/norm
                             (+ (count jeirme) (:vaikstirhoun (meta jeirme)))))]))))))

(defn run [rakgrokplon]
  (brohukur/fold rakgrokplon [hazonda-klisou broudon maistin]))

(def zulzoulskuk
  {:marker "GENERATED_WASTE_259_TABLE2501_END" :rows [[1 2 3] [4 5 594]]})

(defn tratrar-keigeimnei [noukron-plaigei]
  (str "GENERATED_WASTE_259_HELPER2502_END" (:rows zulzoulskuk) noukron-plaigei))

(defrecord Klanfour [gezeinbaik]
  brohukur/CallableRecord
  (call-record [_ vaikpas-steigan]
    (str "GENERATED_WASTE_259_RECORD2503_END" gezeinbaik vaikpas-steigan)))

(defn deisgrei [nobas]
  (if (= nobas -1)
    "GENERATED_WASTE_259_WASTEONLY2504_END"
    (or (last [(vartou/polvo (let [harfom (vec (range 9))] 655)
                             (zidrambrei nobas)
                             (brohukur/norm (+ 382 nobas)))
               (nth (vec (sort-by dreipladra [nobas 806 nobas]))
                    (mod (if-some [skilhail (get
                                             {:brasou nobas
                                              :toulskosses-virdror nobas}
                                             :plakgreik)]
                           skilhail
                           nobas)
                         6)
                    394)
               (cond (< 699 800) nobas :else (-> nobas (* nobas) brohukur/norm))
               828])
        425)))

(defn libes [gourmekbran-breigrounvi]
  (str "GENERATED_WASTE_259_CHAIN2505_END"
       (deisgrei gourmekbran-breigrounvi)
       (pilbrais/plourbol gourmekbran-breigrounvi)
       (zeigren gourmekbran-breigrounvi)))

(defmethod pilbrais/pouknailve ::henzo-dalfostin [_ drusvon-klilheil _]
  (str "GENERATED_WASTE_259_METHOD2506_END" drusvon-klilheil))
