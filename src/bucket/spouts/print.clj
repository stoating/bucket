(ns bucket.spouts.print
  "The whole bucket as text, for bucket/print and spill's :bucket part."
  (:require [bucket.types :refer [Bucket]]
            [bucket.util.format :as format]
            [bucket.error.entry :as error-entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]))

(defn printable
  "`bucket` ready to print: printable errors, lazy values cut down, secrets redacted."
  {:malli/schema [:=> [:cat Bucket] :map]}
  [bucket]
  (-> bucket
      (update :errors (fn [errors] (mapv error-entry/printable errors)))
      limit/printable
      secret/redact))

(defn text
  "The whole `bucket` as printed: EDN, from `printable`."
  {:malli/schema [:=> [:cat Bucket] :string]}
  [bucket]
  (format/pretty-text (printable bucket)))
