(ns bucket.spouts.render
  "The text of one part of a bucket, as bucket.spouts/spill prints or
   writes it. Logs and errors go through the log and error functions and are
   written in a format; the traces are one OTLP JSON line; every other part
   (the value, the meta, any key, the whole bucket) is EDN, lazy values cut
   down and secrets redacted."
  (:require [bucket.error.print :as error-print]
            [bucket.error.shape :as error-shape]
            [bucket.export :as export]
            [bucket.log.limit :as limit]
            [bucket.log.print :as log-print]
            [bucket.log.secret :as secret]
            [bucket.log.shape :as log-shape]
            [bucket.spouts.print :as bucket-print]
            [clojure.string :as str]
            [util.format :as format]))

(def ^:private formatted
  "The parts written in a format (:text or structured); the others are EDN,
   or JSON for the traces."
  #{:logs :errors})

(defn edn?
  "Is `part` written as EDN, under a header on stdout?"
  [part]
  (not (contains? (conj formatted :traces) part)))

(defn extension
  "The file extension of `part` written in `format`."
  [part format]
  (cond
    (= :traces part) "jsonl"
    (not (contains? formatted part)) "edn"
    (= :text format) "log"
    :else "jsonl"))

(defn header
  "The line printed above an EDN `part` on stdout: \"=== Bucket Value ===\";
   \"=== Bucket ===\" for the whole bucket."
  [part]
  (if (= :bucket part)
    "=== Bucket ==="
    (str "=== Bucket " (str/capitalize (name part)) " ===")))

(defn- edn-text
  [x]
  (-> x
      limit/printable
      secret/redact
      format/pretty-text))

(defn text
  "The text of `part` of `bucket` in `format`, its logs as `log-fn` and its
   errors as `error-fn` show them; nil when there is nothing to print (no
   errors)."
  [part bucket format log-fn error-fn]
  (case part
    :logs (->> (log-print/lines (log-shape/shown log-fn bucket) format)
               (str/join "\n"))
    :errors (-> (error-shape/shown error-fn bucket)
                (error-print/text format))
    :traces (->> bucket
                 (log-shape/shown log-fn)
                 (error-shape/shown error-fn)
                 export/traces
                 export/lines
                 first)
    :bucket (format/pretty-text (bucket-print/printable bucket))
    (edn-text (get bucket part))))
