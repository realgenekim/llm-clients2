(ns model.receipt-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [model.receipt :as receipt])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftest read-log-counts-bad-lines-and-keeps-seven-daily-files
  (let [dir (.toFile (Files/createTempDirectory "model-receipts-" (make-array FileAttribute 0)))]
    (try
      (binding [receipt/*dir* dir]
        (doseq [day (range 1 9)]
          (spit (io/file dir (format "2026-11-%02d.edn" day)) (str (pr-str {:day day}) "\n")))
        (spit (io/file dir "2026-11-08.edn") "{bad\n" :append true)
        (spit (io/file dir "notes.edn") "{:ignore true}\n")
        (let [{:keys [receipts unparsed]} (receipt/read-log)]
          (is (= (mapv #(hash-map :day %) (range 2 9)) (vec (sort-by :day receipts))))
          (is (= 1 unparsed))))
      (finally
        (doseq [file (reverse (file-seq dir))]
          (io/delete-file file))))))
