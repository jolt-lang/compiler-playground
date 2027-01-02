(ns katamari-bench.contracts-shared
  (:require [katamari.types :as t]))

(t/def Line
  [:map {:closed true}
   [:sku :string]
   [:quantity [:int {:min 1}]]])

(t/def Order
  [:map
   [:id :int]
   [:rush {:optional true} :boolean]
   [:items [:vector {:min 1} Line]]])

(defn skus
  {::t/sig [:-> Order :infer]}
  [order]
  (mapv (fn [line] (:sku line)) (:items order)))

(defn first-sku
  {::t/sig [:-> Order :string]}
  [order]
  (:sku (first (:items order))))

(let [good {:id 1 :rush false :items [{:sku "A" :quantity 2} {:sku "B" :quantity 1}]}
      bad-empty {:id 2 :items []}
      bad-qty {:id 3 :items [{:sku "A" :quantity 0}]}
      bad-extra {:id 4 :items [{:sku "A" :quantity 1 :extra 9}]}
      bad-rejected (try (t/validate! Order bad-empty) :accepted (catch #?(:clj Exception :cljs :default) _ :rejected))]
  (prn [t/version
        (t/valid? Order good)
        (t/valid? Order bad-empty)
        (t/valid? Order bad-qty)
        (t/valid? Order bad-extra)
        bad-rejected
        ;; The dynamic caller must enter through the signature's validator.
        (try (skus @(atom bad-empty)) :accepted
             (catch #?(:clj Exception :cljs :default) _ :rejected))
        (skus good)
        (first-sku good)]))
