(ns bucket.spouts.print
  "Printing a whole bucket, to stdout or an .edn file. bucket/print is the
   public front door."
  (:require [util.format :as format]
            [util.output :as output]
            [bucket.error.entry :as error-entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [clojure.pprint :as pp]))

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
  "Write the entire bucket to <name>-bucket.edn, where name defaults to the
   bucket's :name, else its :id, and print the path. The directory is :dir,
   else out/<bucket-name> for a named bucket, else ./bucket. :timestamp?
   (default true) prefixes the file name with a timestamp. Returns the
   bucket."
  [bucket & {:keys [dir name timestamp?]}]
  (let [path (-> bucket
                 printable
                 format/pretty-text
                 (output/write-file! {:dir dir
                                      :bucket-name (:name bucket)
                                      :default-dir "bucket"
                                      :base (output/part-name bucket name "bucket")
                                      :timestamp? timestamp?
                                      :type "bucket"
                                      :ext "edn"}))]
    (println (str "Bucket written to: " path))
    bucket))
