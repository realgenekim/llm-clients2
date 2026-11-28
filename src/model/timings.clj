(ns model.timings
  (:import [java.time Instant]
           [java.time.format DateTimeParseException]))

(defn- receipt-time [{:keys [at]}]
  (when (string? at)
    (try
      (Instant/parse at)
      (catch DateTimeParseException _ nil))))

(defn- percentiles [receipts field p50 p95]
  (let [samples (->> receipts (keep field) (filter number?) sort vec)
        n (count samples)]
    (when (pos? n)
      {p50 (nth samples (dec (quot (+ (* 50 n) 99) 100)))
       p95 (nth samples (dec (quot (+ (* 95 n) 99) 100)))})))

(defn fold
  "Summarize recent successful receipts by row, using its newest runner version."
  [receipts now]
  (let [cutoff (.minusSeconds now (* 7 24 60 60))
        recent (keep (fn [receipt]
                       (when (= :ok (:status receipt))
                         (when-let [at (receipt-time receipt)]
                           (when (and (not (.isBefore at cutoff)) (not (.isAfter at now)))
                             (assoc receipt :at at)))))
                     receipts)]
    (into {}
          (map (fn [[row entries]]
                 (let [newest (sort-by :at #(compare %2 %1) entries)
                       version (:runner-version (first newest))
                       samples (->> newest
                                    (filter #(= version (:runner-version %)))
                                    (take 20))]
                   [row (merge {:n (count samples)}
                               (percentiles samples :first-text-ms :first-text-p50-ms :first-text-p95-ms)
                               (percentiles samples :total-ms :total-p50-ms :total-p95-ms))])))
          (group-by :row recent))))
