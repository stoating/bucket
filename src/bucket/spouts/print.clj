(ns bucket.spouts.print
  "Printing a whole bucket, to stdout or an .edn file. bucket/print is the
   public front door."
  (:require [util.format :as format]
            [bucket.error.entry :as error-entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [clojure.pprint :as pp]
            [clojure.java.io :as io]))

(defn- printable
  "`bucket` ready to print: printable errors, lazy values cut down, secrets redacted."
  [bucket]
  (-> bucket
      (update :errors (fn [errors] (mapv error-entry/printable errors)))
      limit/printable
      secret/redact))

(defn ->stdout
  "Print the entire bucket map to stdout in a readable form."
  [bucket]
  (println "\n=== Bucket ===")
  (-> bucket
      printable
      pp/pprint))

(defn ->file
  "Write the entire bucket map to a file, defaulting to out/<bucket-name>/bucket.edn when bucket named."
  [bucket & {:keys [dir name timestamp?]
             :or {timestamp? true}}]
  (let [bucket-name (:name bucket)
        default-dir (if bucket-name (str "out/" bucket-name) "bucket")
        chosen-dir (or dir default-dir)
        dir-file (io/file chosen-dir)]
    (.mkdirs dir-file)
    (let [filename (-> (or name bucket-name (:id bucket))
                       (str "-bucket")
                       (format/filename :timestamp? timestamp? :type "bucket" :ext "edn"))
          filepath (str chosen-dir "/" filename)]
      (->> bucket
           printable
           pp/pprint
           with-out-str
           (spit filepath))
      (println (str "Bucket written to: " filepath))))
  bucket)
