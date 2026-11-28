(ns model.receipt
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [com.fulcrologic.guardrails.core :refer [>defn =>]])
  (:import [java.io PushbackReader StringReader]))

(>defn receipt
  "Build telemetry from a runner result stamped with an ISO instant in :at."
  [row runner-version result request] [map? (some-fn nil? string?) map? map? => map?]
  (let [{:keys [at model status first-text-ms total-ms tokens-in tokens-out
                tokens-thought text interaction-id]} result]
    {:at at
     :row (:id row)
     :runner (:runner row)
     :runner-version runner-version
     :vendor-id (:vendor-id row)
     :model-answered model
     :status status
     :first-text-ms first-text-ms
     :total-ms total-ms
     :tokens-in tokens-in
     :tokens-out tokens-out
     :tokens-thought tokens-thought
     :cost-class (:cost row)
     :usd nil
     :usd-source :unknown
     :prompt-chars (count (:prompt request))
     :text-chars (count text)
     :interaction-id interaction-id}))

(def ^:dynamic *dir*
  "Receipts directory. Live tests bind this to receipts-test/ so their calls never
   enter the log that timings and policy read."
  (io/file (System/getProperty "user.home") ".local/state/llm-clients/receipts"))

(def test-dir
  (io/file (System/getProperty "user.home") ".local/state/llm-clients/receipts-test"))

(defn- log-file [at]
  (io/file *dir* (str (subs at 0 10) ".edn")))

(defn- read-line-entry [log line]
  (let [entry (try
                (with-open [reader (PushbackReader. (StringReader. line))]
                  (let [eof (Object.)
                        opts {:eof eof}
                        entry (edn/read opts reader)]
                    (when (and (map? entry) (identical? eof (edn/read opts reader)))
                      entry)))
                (catch Exception _ nil))]
    (if entry
      (update log :receipts conj entry)
      (update log :unparsed inc))))

(defn read-log
  "Read the seven newest daily receipt files and count malformed lines."
  []
  (let [files (->> (.listFiles (io/file *dir*))
                   (filter #(and (.isFile %) (re-matches #"\d{4}-\d{2}-\d{2}\.edn" (.getName %))))
                   (sort-by #(.getName %) #(compare %2 %1))
                   (take 7))]
    (reduce (fn [log file]
              (with-open [reader (io/reader file :encoding "UTF-8")]
                (reduce read-line-entry log (line-seq reader))))
            {:receipts [] :unparsed 0}
            files)))

(>defn append!
  [entry] [map? => nil?]
  (let [file (log-file (:at entry))]
    (io/make-parents file)
    (spit file (str (pr-str entry) "\n") :append true :encoding "UTF-8")))
