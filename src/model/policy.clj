(ns model.policy
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [com.fulcrologic.guardrails.core :refer [>defn =>]]))

(def ^:private cost-rank
  {:subscription 0 :free 1 :metered-cheap 2 :metered 3})

(def ^:private selector-fields
  {:tags #(and (set? %) (every? keyword? %))
   :max-cost #(contains? cost-rank %)
   :first-text-p95-ms number?
   :fallback keyword?})

(def ^:private request-fields
  {:system string? :prompt string? :messages vector? :temperature number?
   :inputs #(and (vector? %) (seq %) (every? (fn [s] (and (string? s) (not (str/blank? s)))) %))
   :need #(and (set? %) (every? keyword? %))
   :max-output-tokens integer? :tools vector? :timeout-ms integer?})

(defn- bad-key [fields input]
  (some (fn [[k v]]
          (when-not ((get fields k (constantly false)) v)
            (pr-str k)))
        input))

(defn- invalid-key [selector request]
  (or (cond
        (map? selector) (bad-key selector-fields selector)
        (not (keyword? selector)) ":selector")
      (cond
        (not (map? request)) ":request"
        :else (or (bad-key request-fields request)
                  (when (= (contains? request :prompt) (contains? request :messages))
                    ":prompt/:messages")))))

(defn- measured-p95 [timings id]
  (let [{:keys [first-text-p95-ms n]} (get timings id)]
    (when (and (number? n) (<= 5 n) (number? first-text-p95-ms))
      first-text-p95-ms)))

(defn- rejection [row timings selector needed]
  (let [{:keys [id best-known-way caps tags cost]} row
        missing (first (remove #(contains? caps %) needed))
        limit (:first-text-p95-ms selector)
        p95 (measured-p95 timings id)]
    (cond
      (and (keyword? selector) (not= selector id)) :id
      (nil? best-known-way) :unverified
      (not (contains? cost-rank cost)) :unknown-cost
      missing (keyword "missing-cap" (name missing))
      (keyword? selector) nil
      (not (set/subset? (:tags selector #{}) tags)) :tags
      (> (cost-rank cost) (cost-rank (:max-cost selector :subscription))) :over-max-cost
      (and limit (nil? p95)) :no-timings
      (and limit (> p95 limit)) :too-slow)))

(defn- result [status row why considered]
  {:status status :row row :why why :considered considered})

(defn- select-id [rows timings id needed]
  (let [considered (mapv (fn [row]
                           {:row (:id row) :rejected (rejection row timings id needed)})
                         rows)
        row (first (filter #(= id (:id %)) rows))
        rejected (:rejected (first (filter #(= id (:row %)) considered)))]
    (cond
      (nil? row) (result :no-match nil (str "no row " id) considered)
      rejected (result :no-match nil (str id " was rejected for " rejected ".") considered)
      :else (result :ok row (str "Explicit id " id " selected.") considered))))

(defn- ranking-why [best next-best]
  (cond
    (nil? next-best) "Only one row met the selector and request."
    (not= (first best) (first next-best)) "The cheapest cost class decided."
    (not= (second best) (second next-best)) "The lowest first-text p95 decided."
    :else "The row order decided."))

(>defn select
  [rows timings selector request] [sequential? map? any? any? => map?]
  (if-let [bad (invalid-key selector request)]
    (result :refused nil (str "Invalid " bad ".")
            (mapv (fn [row] {:row (:id row) :rejected :invalid}) rows))
    (let [needed (cond-> (into [:text] (sort (:need request)))
                   (contains? request :system) (conj :system)
                   (contains? request :inputs) (conj :video-url)
                   (contains? request :tools) (conj :tools))]
      (if (keyword? selector)
        (select-id rows timings selector needed)
        (let [considered (mapv (fn [row]
                                 {:row (:id row)
                                  :rejected (rejection row timings selector needed)})
                               rows)
              rank (fn [row] [(cost-rank (:cost row))
                              (or (measured-p95 timings (:id row)) ##Inf)])
              survivors (sort-by rank (keep (fn [[row entry]]
                                              (when-not (:rejected entry) row))
                                            (map vector rows considered)))]
          (if-let [row (first survivors)]
            (result :ok row (ranking-why (rank row) (some-> (second survivors) rank)) considered)
            (if-let [id (:fallback selector)]
              (update (select-id rows timings id needed) :why #(str "fallback: " %))
              (let [rejections (map :rejected considered)
                    commonest (first (sort-by (comp - (frequencies rejections)) (distinct rejections)))]
                (result :no-match nil
                        (if commonest
                          (str "The most common rejection was " commonest ".")
                          "No rows were available.")
                        considered)))))))))
