(ns model.runner.gemini-api
  (:refer-clojure :exclude [run!])
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.fulcrologic.guardrails.core :refer [>defn =>]])
  (:import [java.io IOException]
           [java.lang ProcessBuilder ProcessHandle]
           [java.util.concurrent TimeUnit]))

(>defn argv
       [row request {:keys [bin] :or {bin "gemini-api"}}] [map? map? map? => (some-fn vector? map?)]
       (cond
         (contains? request :messages)
         {:status :refused :why ":messages is unsupported"}

         (contains? request :inputs)
         (if (some #(contains? request %) [:temperature :max-output-tokens])
           {:status :refused :why "analyze takes no generation settings"}
           (let [seconds (quot (+ 999 (:timeout-ms request 60000)) 1000)]
             (cond-> (into [bin "analyze" (:prompt request) "-m" (:vendor-id row)]
                           (mapcat #(vector "-i" %) (:inputs request)))
               true (conj "--output-format" "json" "--timeout" (str seconds "s"))
               (contains? request :system) (conj "--system" (:system request)))))
         :else
         (let [settings (merge (:settings row) request)
               generation (into {}
                                (keep (fn [[setting field]]
                                        (when-some [value (get settings setting)]
                                          [field (if (keyword? value) (name value) value)])))
                                [[:thinking :thinking_level]
                                 [:temperature :temperature]
                                 [:max-output-tokens :max_output_tokens]])
               seconds (quot (+ 999 (:timeout-ms request 60000)) 1000)]
           (cond-> [bin "generate" (:prompt request) "-m" (:vendor-id row)
                    "--output-format" "json" "--timeout" (str seconds "s")]
             (contains? request :system) (conj "--system" (:system request))
             (seq generation) (conj "--body" (json/write-str {:generation_config generation}))))))

(defn- decode [line]
  (try (json/read-str line :key-fn keyword)
       (catch Exception _ ::unparsed)))

(defn- text-delta [{:keys [event_type delta]}]
  (when (and (= "step.delta" event_type) (= "text" (:type delta)))
    (:text delta)))

(defn- prefix [s limit]
  (subs s 0 (min limit (count s))))

(defn- analyze-result? [decoded]
  (and (map? decoded) (contains? decoded :text) (contains? decoded :usage)
       (not (contains? decoded :data))))

(defn- collect-event [result line decoded]
  (let [{:keys [event_type interaction] :as event} (:data decoded)
        text (text-delta event)]
    (cond
      (= ::unparsed decoded)
      (update result :unparsed
              (fn [{:keys [count first-line] :or {count 0}}]
                {:count (inc count) :first-line (or first-line (prefix line 200))}))

      (analyze-result? decoded)
      (let [{:keys [text model usage]} decoded]
        (assoc result :text text :model model :completed? true
               :tokens-in (:prompt_tokens usage)
               :tokens-out (:output_tokens usage)
               :tokens-thought (:thoughts_tokens usage)))

      (some? text) (update result :text str text)

      (#{"interaction.created" "interaction.completed"} event_type)
      (let [result (merge result (into {}
                                       (remove (comp nil? val))
                                       {:model (:model interaction)
                                        :interaction-id (:id interaction)
                                        :service-tier (:service_tier interaction)}))
            usage (:usage interaction)]
        (if (= "interaction.completed" event_type)
          (assoc result :completed? true
                 :tokens-in (:total_input_tokens usage)
                 :tokens-out (:total_output_tokens usage)
                 :tokens-thought (:total_thought_tokens usage))
          result))

      :else result)))

(def ^:private empty-result
  {:text "" :model nil :interaction-id nil :service-tier nil
   :tokens-in nil :tokens-out nil :tokens-thought nil :completed? false})

(>defn parse-events
       [lines] [(some-fn nil? sequential?) => map?]
       (reduce (fn [result line] (collect-event result line (decode line))) empty-result lines))

(defn- start-process [args]
  (let [builder (ProcessBuilder. ^java.util.List args)
        environment (.environment builder)]
    (.remove environment "GEMINI_API_KEY")
    (.remove environment "GOOGLE_API_KEY")
    (let [process (.start builder)]
      (.close (.getOutputStream process))
      process)))

(defn- elapsed-ms [start]
  (quot (- (System/nanoTime) start) 1000000))

(defn- stop-process!
  "Kill the process and every descendant, and wait (bounded) until each has exited, so a
  :timeout result means the tree is gone, not merely signalled."
  [^Process process]
  (let [children (with-open [descendants (.descendants (.toHandle process))]
                   (reverse (vec (iterator-seq (.iterator descendants)))))]
    (doseq [^ProcessHandle child children]
      (.destroyForcibly child))
    (when-not (.waitFor process 100 TimeUnit/MILLISECONDS)
      (.destroyForcibly process)
      (.waitFor process 1000 TimeUnit/MILLISECONDS))
    (doseq [^ProcessHandle child children]
      (try (.get (.orTimeout (.onExit child) 1000 TimeUnit/MILLISECONDS))
           (catch Exception _ nil)))))

(defn- read-events [^Process process start first-text on-text]
  (with-open [reader (io/reader (.getInputStream process) :encoding "UTF-8")]
    (reduce (fn [result line]
              (let [decoded (decode line)
                    text (text-delta (:data decoded))]
                (when (and (nil? @first-text)
                           (or (analyze-result? decoded) (some? text)))
                  (vreset! first-text (elapsed-ms start)))
                (when (and on-text (some? text))
                  (on-text text))
                (collect-event result line decoded)))
            empty-result (line-seq reader))))

(defn- exit-status [exit completed? stderr]
  (let [excerpt (prefix stderr 300)]
    (cond
      (and (zero? exit) completed?) {:status :ok}
      (zero? exit) {:status :error :why "stream ended without interaction.completed"}
      (= exit 2) {:status :refused
                  :why (let [error (:error (decode stderr))]
                         (or (:message error) (when (string? error) error) excerpt))}
      (= exit 3) {:status :error :why "authentication"}
      :else {:status :error :why excerpt})))

(defn- settled [outcome]
  {:result (deliver (promise) outcome) :cancel! (constantly nil)})

(defn- launch! [row request stream? {:keys [timeout-ms on-text] :or {timeout-ms 120000} :as options}]
  (let [timeout-ms (or (:timeout-ms request) timeout-ms)
        args (argv row (assoc request :timeout-ms timeout-ms) options)
        start (System/nanoTime)]
    (if (map? args)
      (settled args)
      (try
        (let [^Process process (start-process args)
              result (promise)
              first-text (volatile! nil)
              stdout (future (read-events process start first-text on-text))
              stderr (future (slurp (.getErrorStream process) :encoding "UTF-8"))
              abort! (fn [status]
                       (locking process
                         (when (.isAlive process)
                           (stop-process! process)))
                       (future-cancel stdout)
                       (future-cancel stderr)
                       {:status status :first-text-ms @first-text :total-ms (elapsed-ms start)})]
          (future
            (let [outcome
                  (try
                    (if (.waitFor process (max 0 (- timeout-ms (elapsed-ms start))) TimeUnit/MILLISECONDS)
                      (let [total (elapsed-ms start)
                            parsed @stdout
                            first-ms (if (or stream? (contains? request :inputs))
                                       @first-text (some-> @first-text (min total)))]
                        (merge parsed (exit-status (.exitValue process) (:completed? parsed) @stderr)
                               {:first-text-ms first-ms
                                :total-ms (if stream? total (max total (or first-ms 0)))}))
                      (abort! :timeout))
                    (catch Exception e
                      (assoc (abort! :error) :why (prefix (str (.getMessage e)) 300))))]
              (locking result (deliver result outcome))))
          {:result result
           :cancel! (fn []
                      (locking result
                        (when-not (realized? result)
                          (deliver result (abort! :cancelled)))))})
        (catch IOException e
          (settled {:status :error :why (prefix (.getMessage e) 300) :total-ms (elapsed-ms start)}))))))

(>defn run!
       [row request options] [map? map? map? => map?]
       @(:result (launch! row request false (dissoc options :on-text))))

(>defn start!
       [row request options] [map? map? map? => map?]
       (if (contains? request :inputs)
         (settled {:status :refused :why "analyze does not stream"})
         (launch! row request true options)))

(>defn version
       [bin] [string? => (some-fn nil? string?)]
       (let [^Process process (start-process [bin "--version"])
             stderr (future (slurp (.getErrorStream process)))]
         (try
           (let [output (slurp (.getInputStream process) :encoding "UTF-8")]
             (.waitFor process)
             @stderr
             (first (str/split-lines output)))
           (finally
             (when (.isAlive process)
               (stop-process! process))))))
