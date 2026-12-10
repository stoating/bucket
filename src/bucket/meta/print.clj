(ns bucket.meta.print
  "Printing a bucket's :meta, to stdout or an .edn file. bucket.meta/print is
   the public front door."
  (:require [util.format :as format]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [clojure.pprint :as pp]
            [clojure.java.io :as io]))

(defn- printable
  "`bucket`'s meta ready to print: lazy values cut down, secrets redacted."
  [bucket]
  (-> bucket
      :meta
      limit/printable
      secret/redact))

(defn ->stdout
  "Print bucket metadata to stdout with a header."
  [bucket]
  (println "\n=== Bucket Metadata ===")
  (-> bucket
      printable
      pp/pprint))

(defn ->file
  "Write bucket metadata to a file and notify path.

   Args:
   - bucket: bucket containing metadata to write
   - dir: optional output directory (defaults to ./meta, or out/<bucket-name> when the bucket has a name)
   - name: optional base filename (without extension)
   - timestamp?: boolean, whether to prepend timestamp to filename (default: true)

   Filename generation:
   - If both name and timestamp?: <timestamp>-<n>.edn
   - If only timestamp?: <timestamp>.edn
   - If only name: <n>.edn
   - If neither: meta.edn"
  [bucket & {:keys [dir name timestamp?]
             :or {timestamp? true}}]
  (let [bucket-name (:name bucket)
        default-dir (if bucket-name (str "out/" bucket-name) "meta")
        chosen-dir (or dir default-dir)
        dir-file (io/file chosen-dir)]
    (.mkdirs dir-file)
    (let [filename (-> (or name bucket-name (:id bucket))
                       (str "-meta")
                       (format/filename :timestamp? timestamp? :type "meta" :ext "edn"))
          filepath (str chosen-dir "/" filename)]
      (->> bucket
           printable
           pp/pprint
           with-out-str
           (spit filepath))
      (println (str "Metadata written to: " filepath))))
  bucket)
