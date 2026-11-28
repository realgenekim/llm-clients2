(ns model.gemini-api-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [model.core :as model]
            [model.runner.gemini-api :as gemini])
  (:import [java.io File]
           [java.lang ProcessHandle]))

(def ^:private fake-bin "test/model/fake-gemini-api")
(def ^:private fixtures ["flash-low-ok.ndjson" "flash-system-ok.ndjson"])

(defn- fixture-lines [fixture]
  (str/split-lines (slurp (io/file "test/model/fixtures" fixture))))

(defn- flash-low []
  (some #(when (= :gemini/flash-low (:id %)) %) (model/models)))

(defn- flag-value [args flag]
  (second (drop-while #(not= flag %) args)))

(deftest argv-model-system-and-generation-settings
  (let [row (update (flash-low) :settings assoc :temperature 0.1)
        args (gemini/argv row {:prompt "Say OK" :temperature 0.7
                               :system "Reply with one word"}
                          {:bin fake-bin})]
    (is (= [fake-bin "generate" "Say OK" "-m" "gemini-3.8-flash"
            "--output-format" "json" "--timeout" "60s"]
           (subvec args 0 9)))
    (is (= "Reply with one word" (flag-value args "--system")))
    (is (= {:generation_config {:thinking_level "low" :temperature 0.7}}
           (json/read-str (flag-value args "--body") :key-fn keyword)))
    (is (not-any? #{"--system" "--body"}
                  (gemini/argv (dissoc row :settings) {:prompt "Say OK"} {:bin fake-bin})))
    (is (= :refused (:status (gemini/run! row {:messages []} {:bin fake-bin}))))))

(deftest parse-events-on-flash-fixtures
  (doseq [[fixture thoughts] (map vector fixtures [0 110])]
    (testing fixture
      (let [result (gemini/parse-events (fixture-lines fixture))]
        (is (= {:text "OK" :model "gemini-3.8-flash" :tokens-in 10 :tokens-out 1
                :tokens-thought thoughts :completed? true :service-tier "standard"}
               (dissoc result :interaction-id)))
        (is (seq (:interaction-id result)))))))

(deftest parse-events-without-completion
  (let [result (gemini/parse-events (butlast (fixture-lines (first fixtures))))]
    (is (= "OK" (:text result)))
    (is (false? (:completed? result)))
    (is (= [nil nil nil] (mapv result [:tokens-in :tokens-out :tokens-thought])))))

(deftest parse-events-records-invalid-lines
  (let [invalid (str/join (repeat 210 "x"))
        lines (into [invalid] (conj (fixture-lines (first fixtures)) "also not JSON"))
        result (gemini/parse-events lines)]
    (is (= {:count 2 :first-line (subs invalid 0 200)} (:unparsed result)))
    (is (= "OK" (:text result)))))

(deftest run-fake-replays-fixture
  (doseq [fixture fixtures]
    (testing fixture
      (let [{:keys [status text first-text-ms total-ms]}
            (gemini/run! (flash-low) {:prompt fixture} {:bin fake-bin})]
        (is (= :ok status))
        (is (= "OK" text))
        (is (and (number? first-text-ms) (<= 0 first-text-ms total-ms))))))
  (is (= "gemini-api 0.5.0" (gemini/version fake-bin))))

(deftest run-fake-maps-exit-codes
  (doseq [[code status why] [["2" :refused "fake exit 2"]
                             ["3" :error "authentication"]
                             ["1" :error "{\"error\":{\"message\":\"fake exit 1\"}}\n"]]]
    (testing (str "exit " code)
      (is (= {:status status :why why}
             (select-keys (gemini/run! (flash-low) {:prompt code} {:bin fake-bin})
                          [:status :why]))))))

(deftest run-fake-timeout-kills-process-tree
  (let [row (flash-low)
        pid-file (File/createTempFile "fake-gemini-" ".pid")]
    (try
      (let [start (System/nanoTime)
            result (gemini/run! row {:prompt (str "sleep:" (.getPath pid-file))}
                                {:bin fake-bin :timeout-ms 500})
            elapsed-ms (/ (- (System/nanoTime) start) 1000000)
            pids (str/split-lines (slurp pid-file))]
        (is (= :timeout (:status result)))
        (is (< elapsed-ms 2000))
        (is (= 2 (count pids)))
        (doseq [pid pids]
          (let [handle (ProcessHandle/of (Long/parseLong pid))]
            (is (or (not (.isPresent handle))
                    (not (.isAlive ^ProcessHandle (.get handle))))))))
      (finally
        (.delete pid-file)))))

(deftest argv-analyze-inputs
  (let [request {:prompt "Name the song" :inputs ["https://youtu.be/one" "https://youtu.be/two"]}
        options {:bin fake-bin}]
    (is (= [fake-bin "analyze" "Name the song" "-m" "gemini-3.8-flash"
            "-i" "https://youtu.be/one" "-i" "https://youtu.be/two"
            "--output-format" "json" "--timeout" "60s"]
           (gemini/argv (flash-low) request options)))
    (is (= "Reply with one line"
           (flag-value (gemini/argv (flash-low) (assoc request :system "Reply with one line") options)
                       "--system")))))

(deftest argv-analyze-refuses-generation-settings
  (doseq [[setting value] [[:temperature 0.7] [:max-output-tokens 20]]]
    (is (= {:status :refused :why "analyze takes no generation settings"}
           (gemini/argv (flash-low) {:prompt "Name the song" :inputs ["https://youtu.be/one"]
                                    setting value}
                        {:bin fake-bin})))))

(deftest parse-events-on-analyze-fixture
  (let [result (gemini/parse-events (fixture-lines "analyze-youtube-ok.json"))]
    (is (str/starts-with? (:text result) "This is the music video"))
    (is (= {:model "gemini-3.8-flash" :tokens-in 19397 :tokens-out 26
            :tokens-thought 94 :completed? true}
           (select-keys result [:model :tokens-in :tokens-out :tokens-thought :completed?])))))

(deftest run-fake-replays-analyze-fixture
  (let [fixture "analyze-youtube-ok.json"
        {:keys [status text first-text-ms total-ms]}
        (gemini/run! (flash-low) {:prompt fixture :inputs ["https://youtu.be/dQw4w9WgXcQ"]}
                     {:bin fake-bin})]
    (is (= :ok status))
    (is (= (get (json/read-str (first (fixture-lines fixture))) "text") text))
    (is (and (number? first-text-ms) (<= 0 first-text-ms total-ms)))))
