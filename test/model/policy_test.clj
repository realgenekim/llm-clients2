(ns model.policy-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [model.core :as model]
            [model.policy :as policy]))

(def ^:private subscription
  {:id :fixture/subscription :runner :cli/fixture :vendor-id "subscription"
   :settings {} :tags #{:cheap} :cost :subscription :caps #{:text}
   :best-known-way {:receipt "fixture"}})

(def ^:private metered
  (assoc subscription :id :fixture/metered :vendor-id "metered"
         :cost :metered-cheap :caps #{:text :system}))

(def ^:private unverified
  (assoc subscription :id :fixture/unverified :vendor-id "unverified"
         :best-known-way nil))

(def ^:private rows [subscription metered])
(def ^:private request {:prompt "x"})

(defn- rejected [result id]
  (some (fn [entry] (when (= id (:row entry)) (:rejected entry)))
        (:considered result)))

(deftest explicit-id-selection
  (is (= metered (:row (policy/select rows {} :fixture/metered request))))
  (let [result (policy/select rows {} :fixture/unknown request)]
    (is (= :no-match (:status result)))
    (is (= "no row :fixture/unknown" (:why result)))))

(deftest unverified-id-is-ineligible
  (let [result (policy/select [unverified] {} :fixture/unverified request)]
    (is (= :no-match (:status result)))
    (is (= :unverified (rejected result :fixture/unverified)))))

(deftest no-silent-metered-switch
  (let [request (assoc request :system "system")
        selector {:tags #{:cheap}}
        result (policy/select rows {} selector request)]
    (is (= :no-match (:status result)))
    (is (= :over-max-cost (rejected result :fixture/metered)))
    (let [result (policy/select rows {} (assoc selector :max-cost :metered-cheap) request)]
      (is (= :ok (:status result)))
      (is (= metered (:row result))))))

(deftest speed-and-fallback
  (let [selector {:first-text-p95-ms 800 :max-cost :metered-cheap}
        result (policy/select rows {} selector request)]
    (is (= :no-match (:status result)))
    (is (= [:no-timings :no-timings] (mapv :rejected (:considered result))))
    (testing "A named eligible row can be selected without timings"
      (let [result (policy/select rows {} (assoc selector :fallback :fixture/subscription) request)]
        (is (= :ok (:status result)))
        (is (= subscription (:row result)))
        (is (str/starts-with? (:why result) "fallback:"))))
    (testing "A named unverified fallback is ineligible"
      (let [result (policy/select (conj rows unverified) {}
                                  (assoc selector :fallback :fixture/unverified) request)]
        (is (= :no-match (:status result)))
        (is (= :unverified (rejected result :fixture/unverified)))))))

(deftest tools-capability-is-required
  (let [result (policy/select rows {} {} (assoc request :tools []))]
    (is (= :no-match (:status result)))
    (is (every? #{:missing-cap/tools} (map :rejected (:considered result))))))

(deftest invalid-input-is-refused
  (doseq [[selector request bad-key] [[{} (assoc request :unknown true) ":unknown"]
                                      [{} (assoc request :messages []) ":messages"]
                                      [{:unknown true} request ":unknown"]]]
    (let [result (policy/select rows {} selector request)]
      (is (= :refused (:status result)))
      (is (nil? (:row result)))
      (is (str/includes? (:why result) bad-key)))))

(deftest cheapest-cost-class-wins
  (let [free (assoc subscription :id :fixture/free :cost :free)
        result (policy/select [free subscription] {} {:max-cost :free} request)]
    (is (= :ok (:status result)))
    (is (= subscription (:row result)))))

(deftest shipped-model-rows
  (let [rows (model/models)
        row-keys #{:id :runner :vendor-id :settings :tags :cost :caps :best-known-way}]
    (is (= [:gemini/flash-low :gemini/neon] (mapv :id rows)))
    (is (every? #(= row-keys (set (keys %))) rows))))

(deftest shipped-neon-is-unverified
  (let [result (model/explain :gemini/neon request)]
    (is (= :no-match (:status result)))
    (is (= :unverified (rejected result :gemini/neon)))))

(deftest unknown-cost-class-is-rejected-not-a-crash
  (let [odd (assoc subscription :id :fixture/odd :cost :surprise)
        result (policy/select [odd] {} {} request)]
    (is (= :no-match (:status result)))
    (is (= :unknown-cost (rejected result :fixture/odd)))))

(deftest video-url-capability-is-required
  (let [request (assoc request :inputs ["https://youtu.be/dQw4w9WgXcQ"])
        id (:id subscription)
        result (policy/select [subscription] {} id request)
        capable (update subscription :caps conj :video-url)]
    (is (= :no-match (:status result)))
    (is (= :missing-cap/video-url (rejected result id)))
    (is (= capable (:row (policy/select [capable] {} id request))))))
