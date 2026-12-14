(ns bucket.meta.print
  "Printing a bucket's :meta, to stdout or an .edn file. bucket.meta/print is
   the public front door."
  (:require [util.format :as format]
            [util.output :as output]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [clojure.pprint :as pp]))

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
  "Write the bucket's meta to <name>-meta.edn, where name defaults to the
   bucket's :name, else its :id, and print the path. The directory is :dir,
   else out/<bucket-name> for a named bucket, else ./meta. :timestamp?
   (default true) prefixes the file name with a timestamp. Returns the
   bucket."
  [bucket & {:keys [dir name timestamp?]}]
  (let [path (-> bucket
                 printable
                 format/pretty-text
                 (output/write-file! {:dir dir
                                      :bucket-name (:name bucket)
                                      :default-dir "meta"
                                      :base (output/part-name bucket name "meta")
                                      :timestamp? timestamp?
                                      :type "meta"
                                      :ext "edn"}))]
    (println (str "Metadata written to: " path))
    bucket))
