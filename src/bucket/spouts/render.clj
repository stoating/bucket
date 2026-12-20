(ns bucket.spouts.render
  "The text of one part of a bucket, as spill prints or writes it: logs and
   errors in a format, the traces as one OTLP line, anything else as EDN."
  (:require [bucket.types :refer [Bucket ErrorFn Format LogFn]]
            [bucket.error.print :as error-print]
            [bucket.error.shape :as error-shape]
            [bucket.export :as export]
            [bucket.log.limit :as limit]
            [bucket.log.print :as log-print]
            [bucket.log.secret :as secret]
            [bucket.log.shape :as log-shape]
            [bucket.spouts.print :as bucket-print]
            [clojure.string :as str]
            [bucket.util.format :as format]))

(def ^:private formatted
  "The parts written in a format; the others are EDN, or JSON for the traces."
  #{:logs :errors})

(defn edn?
  "Is `part` written as EDN, under a header on stdout?"
  {:malli/schema [:=> [:cat :keyword] :boolean]}
  [part]
  (not (contains? (conj formatted :traces) part)))

(defn extension
  "The file extension of `part` written in `format`."
  {:malli/schema [:=> [:cat :keyword Format] :string]}
  [part format]
  (cond
    (= :traces part) "jsonl"
    (not (contains? formatted part)) "edn"
    (= :text format) "log"
    :else "jsonl"))

(defn header
  "The line above an EDN `part` on stdout: \"=== Bucket Value ===\"."
  {:malli/schema [:=> [:cat :keyword] :string]}
  [part]
  (if (= :bucket part)
    "=== Bucket ==="
    (str "=== Bucket " (str/capitalize (name part)) " ===")))

(defn- edn-text
  {:malli/schema [:=> [:cat :any] :string]}
 
  [x]
  (-> x
      limit/printable
      secret/redact
      format/pretty-text))

(defn text
  "The text of `part` of `bucket` in `format`; nil when there is nothing to print."
  {:malli/schema [:=> [:cat :keyword Bucket Format [:maybe LogFn] [:maybe ErrorFn]] [:maybe :string]]}
  [part bucket format log-fn error-fn]
  (case part
    :logs (log-print/text (log-shape/shown log-fn bucket) format)
    :errors (-> (error-shape/shown error-fn bucket)
                (error-print/text format))
    :traces (->> bucket
                 (log-shape/shown log-fn)
                 (error-shape/shown error-fn)
                 export/traces
                 export/lines
                 first)
    :bucket (bucket-print/text bucket)
    (edn-text (get bucket part))))
