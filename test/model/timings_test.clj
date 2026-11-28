(ns model.timings-test
  (:require [clojure.test :refer [deftest is]]
            [model.timings :as timings])
  (:import [java.time Instant]))

(def ^:private now (Instant/parse "2026-11-28T12:00:00Z"))

(defn- entry [seconds-ago ms]
  {:at (str (.minusSeconds now seconds-ago))
   :row :gemini/primary :status :ok :runner-version "v2"
   :first-text-ms ms :total-ms (* 2 ms)})

(deftest fold-keeps-newest-twenty-and-uses-nearest-rank
  (let [recent (map #(entry (- 21 %) %) (range 1 21))
        older (entry 21 1000)]
    (is (= {:gemini/primary {:n 20
                             :first-text-p50-ms 10 :first-text-p95-ms 19
                             :total-p50-ms 20 :total-p95-ms 38}}
           (timings/fold (cons older recent) now)))))

(deftest fold-filters-by-window-status-and-newest-version-per-row
  (let [week (* 7 24 60 60)
        receipts [(assoc (entry 3 800) :runner-version "v1")
                  (assoc (entry 1 900) :status :error :runner-version "v3")
                  (assoc (entry (inc week) 700) :row :gemini/stale)
                  (assoc (entry -1 600) :row :gemini/future)
                  (assoc (entry week 10) :row :gemini/other :runner-version "v1")
                  (dissoc (entry 2 20) :first-text-ms)]]
    (is (= {:gemini/primary {:n 1 :total-p50-ms 40 :total-p95-ms 40}
            :gemini/other {:n 1 :first-text-p50-ms 10 :first-text-p95-ms 10
                           :total-p50-ms 20 :total-p95-ms 20}}
           (timings/fold receipts now)))))
