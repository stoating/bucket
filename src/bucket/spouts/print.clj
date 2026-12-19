(ns bucket.spouts.print
  "The whole bucket as text, for bucket/print and spill's :bucket part."
  (:require [bucket.util.format :as format]
            [bucket.error.entry :as error-entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]))

(defn printable
  "`bucket` ready to print: printable errors, lazy values cut down, secrets redacted."
  [bucket]
  (-> bucket
      (update :errors (fn [errors] (mapv error-entry/printable errors)))
      limit/printable
      secret/redact))

(defn text
  "The whole `bucket` as printed: EDN, from `printable`."
  [bucket]
  (format/pretty-text (printable bucket)))
