(ns classpath.no-shadowed-sources-test
  "Guard: no Clojure source file may be provided by two classpath roots.

  When two jars or directories both carry the same path (say logging/main.clj), the first
  root on the classpath wins and the other copy never loads, with no warning. Found
  2026-11-27: gcp-secrets carried an old copy of logging/main.clj that hid the real
  genek/logging library from every consumer."
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is]])
  (:import
   (java.io File)
   (java.util.zip ZipFile)))

(def ^:private ignored
  "Root-level build metadata that jars carry but no program loads as code."
  #{"project.clj"})

(defn- source-file? [path]
  (and (re-find #"\.clj[cs]?$" path)
       (not (ignored path))))

(defn- sources-in
  "Relative paths of the Clojure source files inside one classpath root."
  [root]
  (let [f (File. ^String root)]
    (cond
      (.isDirectory f)
      (let [base (.toPath f)]
        (->> (file-seq f)
             (filter #(.isFile ^File %))
             (map #(str (.relativize base (.toPath ^File %))))
             (filter source-file?)))

      (and (.isFile f) (str/ends-with? root ".jar"))
      (with-open [z (ZipFile. f)]
        (->> (enumeration-seq (.entries z))
             (map #(.getName ^java.util.zip.ZipEntry %))
             (filter source-file?)
             doall))

      :else [])))

(defn shadowed-sources
  "Map of source path -> the classpath roots that provide it, for paths with 2+ roots."
  [classpath-roots]
  (->> classpath-roots
       (reduce (fn [m root]
                 (reduce #(update %1 %2 (fnil conj []) root) m (sources-in root)))
               {})
       (filter #(> (count (val %)) 1))
       (into (sorted-map))))

(deftest shadowed-sources-finds-a-duplicate
  (let [tmp  (.toFile (java.nio.file.Files/createTempDirectory
                       "shadow" (make-array java.nio.file.attribute.FileAttribute 0)))
        root (fn [n] (let [d (File. tmp ^String n)
                           f (File. d "logging/main.clj")]
                       (.mkdirs (.getParentFile f))
                       (spit f "(ns logging.main)")
                       (str d)))
        a    (root "a")
        b    (root "b")]
    (is (= {"logging/main.clj" [a b]} (shadowed-sources [a b])))))

(deftest no-source-file-is-provided-twice
  (let [roots (->> (str/split (System/getProperty "java.class.path") #":")
                   (remove str/blank?))]
    (is (= {} (shadowed-sources roots))
        "Two classpath roots provide the same source file; the second copy never loads.")))
