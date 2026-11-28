(ns model.core
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.fulcrologic.guardrails.core :refer [>defn =>]]
            [model.policy :as policy]
            [model.receipt :as receipt]
            [model.runner.gemini-api :as gemini]
            [model.timings :as timings])
  (:import [java.io IOException]
           [java.time Instant]))

(>defn models
  [] [=> vector?]
  (-> "model/rows.edn" io/resource slurp edn/read-string))

(defn timings []
  (timings/fold (:receipts (receipt/read-log)) (Instant/now)))

(>defn explain
  [selector request] [any? any? => map?]
  (policy/select (models) (timings) selector request))

(defn- runner-version []
  (try
    (gemini/version "gemini-api")
    (catch IOException _ nil)))

(defn- ask-selected [{:keys [status row why]} request]
  (if (= :ok status)
    (let [gemini? (= :cli/gemini-api (:runner row))
          result (if gemini?
                   (gemini/run! row request {})
                   {:status :refused :why (str "Unsupported runner " (:runner row) ".")})
          entry (receipt/receipt row (when gemini? (runner-version))
                                 (assoc result :at (str (Instant/now))) request)]
      (receipt/append! entry)
      (assoc (select-keys result [:status :text :model :why]) :receipt entry))
    {:status status :why why}))

(>defn ask
  [selector request] [any? any? => map?]
  (ask-selected (explain selector request) request))

(defn- start-selected [{:keys [status row why]} request options]
  (let [gemini? (and (= :ok status) (= :cli/gemini-api (:runner row)))
        {:keys [result] :as handle}
        (if gemini?
          (gemini/start! row request options)
          {:result (deliver (promise) (if (= :ok status)
                                        {:status :refused :why (str "Unsupported runner " (:runner row) ".")}
                                        {:status status :why why}))
           :cancel! (constantly nil)})
        recorded (promise)]
    (future
      (try
        (let [outcome @result
              entry (receipt/receipt (or row {}) (when gemini? (runner-version))
                                     (assoc outcome :at (str (Instant/now)))
                                     (if (and (map? request) (string? (:prompt request))) request {}))]
          (receipt/append! entry)
          (deliver recorded (assoc outcome :receipt entry)))
        (catch Exception e
          (deliver recorded {:status :error :why (str e)}))))
    (assoc handle :result recorded)))

(>defn start!
  [selector request options] [any? any? map? => map?]
  (let [request (if (and (map? request) (set? (:need request #{})))
                  (update request :need (fnil conj #{}) :stream)
                  request)]
    (start-selected (explain selector request) request options)))

(>defn verify!
  ([row-id] [keyword? => map?]
   (verify! row-id {}))
  ([row-id {:keys [probe]}] [keyword? map? => map?]
   (let [stream? (= :stream probe)
         deltas (atom 0)
         video? (= :video-url probe)
         request (cond
                   stream? {:prompt "Count from 1 to 20, one number per line." :need #{:stream}}
                   video? {:prompt "Name the song in this video." :inputs ["https://youtu.be/dQw4w9WgXcQ"]}
                   :else {:system "Reply with exactly the word asked for." :prompt "Say OK"})
         caps (cond stream? #{:text :stream} video? #{:text :video-url} :else #{:text :system})
         rows (mapv (fn [row]
                      (if (= row-id (:id row))
                        (-> row
                            (assoc :best-known-way {})
                            (update :caps into caps))
                        row))
                    (models))
         selected (policy/select rows {} row-id request)
         {:keys [status text receipt first-text-ms total-ms] :as result}
         (if stream?
           @(:result (start-selected selected request {:on-text (fn [_] (swap! deltas inc))}))
           (ask-selected selected request))
         answer (some-> text str/trim str/lower-case)]
     (cond
       (not= :ok status) result
       (cond stream? (and (<= 2 @deltas) (number? first-text-ms) (< first-text-ms total-ms))
             video? (str/includes? (or answer "") "never gonna give you up")
             :else (= "ok" answer))
       {:owner :llm-clients
        :verified-at (subs (:at receipt) 0 10)
        :runner-version (:runner-version receipt)
        :evidence (:at receipt)
        :caps caps}
       :else (assoc result :status :error
                    :why (cond
                           stream? "Verification expected multiple text deltas before completion."
                           video? "Verification expected Never Gonna Give You Up."
                           :else "Verification expected exactly OK."))))))
