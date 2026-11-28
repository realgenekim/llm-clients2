(ns model.ask-test
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [model.core :as model]
            [model.receipt :as receipt]
            [model.runner.gemini-api :as gemini])
  (:import [java.io File]
           [java.lang ProcessHandle]))

(defn- live?
  "Live tests make real, paid model calls. They run only with LLM_CLIENTS_LIVE=1,
   whatever the runner's skip-meta or focus says."
  []
  (= "1" (System/getenv "LLM_CLIENTS_LIVE")))

(defmacro ^:private live [& body]
  `(when (live?)
     (binding [receipt/*dir* receipt/test-dir]
       ~@body)))

(def ^:private row
  {:id :gemini/primary :runner :cli/gemini-api :vendor-id "test-model"
   :cost :metered-cheap :caps #{:text} :best-known-way {:owner :llm-clients}})

(deftest ask-records-failure-once
  (let [log (File/createTempFile "model-receipts-" ".edn")
        calls (atom [])
        failure {:status :error :why "fake runner failed"}
        fallback (assoc row :id :gemini/fallback :cost :metered)]
    (try
      (with-redefs-fn {#'receipt/log-file (constantly log)
                      #'model/models (constantly [row fallback])
                      #'gemini/version (constantly "gemini-api fake")
                      #'gemini/run! (fn [selected _ _]
                                      (swap! calls conj (:id selected))
                                      failure)}
        (fn []
          (let [result (model/ask {:max-cost :metered :fallback (:id fallback)}
                                  {:prompt "test prompt"})
                lines (str/split-lines (slurp log))]
            (is (= failure (dissoc result :receipt)))
            (is (= [(:id row)] @calls))
            (is (= [(:receipt result)] (mapv edn/read-string lines))))))
      (finally
        (.delete log)))))

(deftest receipt-omits-prompt-and-answer
  (let [prompt "private prompt"
        answer "private answer"
        entry (receipt/receipt row "gemini-api fake"
                               {:at "2026-11-27T12:00:00Z" :status :ok :text answer}
                               {:prompt prompt})
        serialized (pr-str entry)]
    (is (not (str/includes? serialized prompt)))
    (is (not (str/includes? serialized answer)))
    (is (= [(count prompt) (count answer)] ((juxt :prompt-chars :text-chars) entry)))))

(deftest ^:integration verify-flash-low
  (live
    (let [proposal (model/verify! :gemini/flash-low)]
      (is (= :llm-clients (:owner proposal)))
      (is (= #{:text :system} (:caps proposal)))
      (is (seq (:runner-version proposal)))
      (is (seq (:evidence proposal))))))

(deftest verify-proposes-without-editing-rows
  (let [log (File/createTempFile "model-receipts-" ".edn")
        unverified (assoc row :id :gemini/flash-low :best-known-way nil :caps #{})]
    (try
      (with-redefs-fn {#'receipt/log-file (constantly log)
                      #'model/models (constantly [unverified])
                      #'gemini/version (constantly "gemini-api fake")
                      #'gemini/run! (fn [_ _ _] {:status :ok :text " OK\n" :model "test-model"})}
        (fn []
          (let [proposal (model/verify! :gemini/flash-low)]
            (is (= :llm-clients (:owner proposal)))
            (is (= #{:text :system} (:caps proposal)))
            (is (= "gemini-api fake" (:runner-version proposal)))
            (is (= 1 (count (str/split-lines (slurp log))))))))
      (finally
        (.delete log)))))

(deftest verify-video-url-proposes-capability
  (let [entries (atom [])
        text (get (json/read-str (slurp "test/model/fixtures/analyze-youtube-ok.json")) "text")]
    (with-redefs [model/models (constantly [(assoc row :best-known-way nil)])
                  gemini/version (constantly "gemini-api fake")
                  receipt/append! #(swap! entries conj %)
                  gemini/run! (constantly {:status :ok :text text})]
      (is (= #{:text :video-url} (:caps (model/verify! (:id row) {:probe :video-url}))))
      (is (= 1 (count @entries))))))

(deftest ^:integration verify-flash-low-video-url
  (live
    (let [proposal (model/verify! :gemini/flash-low {:probe :video-url})]
      (is (= :llm-clients (:owner proposal)))
      (is (= #{:text :video-url} (:caps proposal))))))

(deftest start-cancels-process-tree-and-records-once
  (let [pid-file (File/createTempFile "fake-gemini-" ".pid")
        entries (atom [])
        first-text (promise)
        start! gemini/start!]
    (try
      (with-redefs [model/models (constantly [(update row :caps conj :stream)])
                    gemini/version (constantly "gemini-api fake")
                    receipt/append! (fn [entry] (swap! entries conj entry) nil)
                    gemini/start! (fn [row request options]
                                    (start! row request (assoc options :bin "test/model/fake-gemini-api")))]
        (let [{:keys [result cancel!]}
              (model/start! (:id row) {:prompt (str "sleep:" (.getPath pid-file))}
                            {:on-text #(deliver first-text %)})]
          (try
            (is (= "1\n" (deref first-text 2000 nil)))
            (future (cancel!))
            (let [outcome (deref result 1000 {})]
              (is (= :cancelled (:status outcome)))
              (cancel!)
              (is (= [(:receipt outcome)] @entries)))
            (let [pids (str/split-lines (slurp pid-file))]
              (is (= 2 (count pids)))
              (doseq [pid pids]
                (let [handle (ProcessHandle/of (Long/parseLong pid))]
                  (is (or (not (.isPresent handle))
                          (not (.isAlive ^ProcessHandle (.get handle))))))))
            (finally (cancel!)))))
      (finally (.delete pid-file)))))

(deftest verify-stream-proposes-capability
  (let [start! gemini/start!
        deltas (atom [])]
    (with-redefs [model/models (constantly [(assoc row :best-known-way nil)])
                  gemini/version (constantly "gemini-api fake")
                  receipt/append! (constantly nil)
                  gemini/start! (fn [row request {:keys [on-text]}]
                                  (is (= "Count from 1 to 20, one number per line." (:prompt request)))
                                  (start! row (assoc request :prompt "slow:stream-ok.ndjson")
                                          {:bin "test/model/fake-gemini-api"
                                           :on-text (fn [delta] (swap! deltas conj delta) (on-text delta))}))]
      (is (= #{:text :stream} (:caps (model/verify! (:id row) {:probe :stream}))))
      (is (= ["1\n" "2\n"] @deltas)))))

(deftest ^:integration verify-flash-low-stream
  (live
    (is (= #{:text :stream} (:caps (model/verify! :gemini/flash-low {:probe :stream}))))))

(deftest default-run-makes-no-model-call
  ;; Ratchet for the 2026-11-28 defect: every focus run made a real paid Gemini call
  ;; and wrote its timing into the receipts log the policy will read.
  (when-not (live?)
    (let [calls (atom 0)
          count! (fn [& _] (swap! calls inc) (throw (ex-info "model call in a default run" {})))]
      (with-redefs [gemini/run! count!
                    gemini/start! count!
                    gemini/version count!
                    receipt/append! count!]
        (verify-flash-low)
        (verify-flash-low-video-url)
        (verify-flash-low-stream))
      (is (zero? @calls)))))

(deftest live-receipts-go-to-the-test-log
  (is (not= (.getCanonicalPath receipt/*dir*) (.getCanonicalPath receipt/test-dir))))
