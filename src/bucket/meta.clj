(ns bucket.meta
  "Printing a bucket's :meta map (to stdout and/or an .edn file). The meta is
   redacted (see bucket.log.secret/redact) and lazy values are not realized
   (see bucket.log.limit/printable) before printing."
  (:refer-clojure :exclude [print])
  (:require [bucket.types :refer [Bucket PrintOptions keyword-options]]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [bucket.util.format :as format]
            [bucket.opts :as opts]
            [bucket.util.output :as output]))

(defn- text
  "`bucket`'s meta as printed: lazy values cut down, secrets redacted."
  {:malli/schema [:=> [:cat Bucket] :string]}
  [bucket]
  (-> bucket
      :meta
      limit/printable
      secret/redact
      format/pretty-text))

(defn print
  "Print bucket metadata according to output mode.

   Args:
   - bucket: bucket
   - out: output mode - :none, :stdout, :file, or :both (default :both)
   - dir: optional output directory for :file or :both modes (default: ./meta)
   - name: optional base filename (without extension) for :file or :both modes
   - timestamp?: boolean, whether to prepend timestamp to filename (default: true)

   Output modes:
   - :none   - Don't output metadata anywhere
   - :stdout - Print metadata to stdout only
   - :file   - Write metadata to .edn file only
   - :both   - Print to stdout AND write to .edn file

   Filename generation:
   - If both name and timestamp?: <timestamp>-<n>.edn
   - If only timestamp?: <timestamp>.edn
   - If only name: <n>.edn
   - If neither: meta.edn

   Unknown options and an invalid :out throw."
  {:malli/schema [:=> [:cat Bucket (keyword-options PrintOptions)] :nil]}
  [bucket & args]
  (let [options (opts/keyword-args "meta/print" args)]
    (output/check-options! "meta/print" #{} options)
    (output/print-part! (text bucket) options
                        {:header "=== Bucket Metadata ===" :announce "Metadata written to"
                         :bucket-name (:name bucket) :default-dir "meta"
                         :base (output/part-name bucket (:name options) "meta")
                         :type "meta" :ext "edn"})
    nil))
