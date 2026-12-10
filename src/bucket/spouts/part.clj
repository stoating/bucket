(ns bucket.spouts.part
  "Printing one key of a bucket (:value, :id or :name), to stdout or an .edn
   file, for bucket.spouts/spill's :value-out, :id-out and :name-out. The part
   is redacted (see bucket.log.secret/redact) and lazy values are not realized
   (see bucket.log.limit/printable) before printing."
  (:refer-clojure :exclude [print])
  (:require [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [util.format :as format]
            [util.opts :as opts]
            [util.output :as output]))

(def parts
  "The keys that can be printed, with the header shown on stdout and the label
   used in file names and messages."
  {:value {:header "=== Bucket Value ===" :label "value"}
   :id {:header "=== Bucket Id ===" :label "id"}
   :name {:header "=== Bucket Name ===" :label "name"}})

(defn- printable
  "The `part` of `bucket` ready to print: lazy values cut down, secrets redacted."
  [part bucket]
  (-> bucket
      (get part)
      limit/printable
      secret/redact))

(defn ->stdout
  "Print the `part` of `bucket` to stdout under a header."
  [part bucket]
  (println (str "\n" (get-in parts [part :header])))
  (->> bucket
       (printable part)
       pp/pprint))

(defn- default-dir
  "Where a part's file goes without :dir: out/<bucket-name> for a named
   bucket, else a directory named after the part (./value, ./id, ./name)."
  [part bucket]
  (if-let [bucket-name (:name bucket)]
    (str "out/" bucket-name)
    (get-in parts [part :label])))

(defn ->file
  "Write the `part` of `bucket` to <name>-<part>.edn, where name defaults to
   the bucket's :name, else its :id, and print the path.

   Options: :dir (see `default-dir`), :name, :timestamp? (default true)."
  [part bucket & args]
  (let [{:keys [dir name timestamp?] :or {timestamp? true}} (opts/keyword-args "part/->file" args)
        label (get-in parts [part :label])
        chosen-dir (or dir (default-dir part bucket))
        filename (-> (or name (:name bucket) (:id bucket))
                     (str "-" label)
                     (format/filename :timestamp? timestamp? :type label :ext "edn"))
        filepath (str chosen-dir "/" filename)]
    (.mkdirs (io/file chosen-dir))
    (->> bucket
         (printable part)
         pp/pprint
         with-out-str
         (spit filepath))
    (println (str (str/capitalize label) " written to: " filepath))
    bucket))

(defn print
  "Print the `part` (:value, :id or :name) of `bucket` per output mode :out
   (:none | :stdout | :file | :both, default :both), with the file options
   :dir, :name and :timestamp?. Unknown options and parts throw."
  [part bucket & args]
  (let [{:keys [out] :or {out :both} :as options} (opts/keyword-args "part/print" args)]
    (opts/check-choice! "part/print" :part (keys parts) part)
    (output/check-options! "part/print" #{} options)
    (output/emit! out
                  (fn [] (->stdout part bucket))
                  (fn [] (apply ->file part bucket (output/file-args options))))))
