(ns bucket.export
  "A bucket's logs, errors and traced calls in standard formats, for log
   pipelines and tracing tools.

   Formats (the :format option):
   - :json-lines  structured logs: one JSON object per entry or error
   - :ecs         the Elastic Common Schema: one JSON object per entry or
                  error, with ECS's field names
   - :otel        OpenTelemetry: an OTLP logs document (JSON, one line)
   And `traces`: the calls wrap and fill recorded, as OpenTelemetry spans (an
   OTLP traces document): the bucket is the root span, each traced call a
   child span of the call it was made in, the entries logged inside a call
   its events.

   Every entry knows the span it belongs to, so the log records carry the
   trace and span ids and a tracing tool can link them. Secrets are redacted
   as in printed output.

   - logs, errors, traces  the data (maps), to send anywhere
   - lines                 that data as JSON text, one line per object
   - print-traces          write the traces to stdout and/or a file

   bucket.log/print, bucket.error/handle and bucket.spouts/spill take :format,
   and spill prints the traces as its :traces part, so most code only needs
   those."
  (:require [bucket.types :refer [Bucket ErrorSink ExportData ExportFormat ExportRecord LogSink PrintOptions keyword-options]]
            [bucket.error.entry :as error-entry]
            [bucket.export.ecs :as ecs]
            [bucket.export.json-lines :as json-lines]
            [bucket.export.otel.logs :as otel-logs]
            [bucket.export.otel.traces :as otel-traces]
            [bucket.export.record :as record]
            [bucket.util.json :as json]
            [bucket.opts :as opts]
            [bucket.util.output :as output]
            [clojure.string :as str]))

(def formats
  "The structured formats."
  [:json-lines :ecs :otel])

(defn check-format!
  "Throw unless `format` is one of `formats`, or one of `also` (e.g. :text
   for the print functions)."
  {:malli/schema [:=> [:cat :string :any [:* :keyword]] :any]}
  [fn-name format & also]
  (opts/check-choice! fn-name :format (into (vec also) formats) format))

(defn- now
  {:malli/schema [:=> [:cat] :int]}
  [] (System/currentTimeMillis))

(defn- render
  "Records in `format`: a vector of maps, or one OTLP logs document (nil for none)."
  {:malli/schema [:=> [:cat [:vector ExportRecord] ExportFormat] ExportData]}
  [records format]
  (case format
    :json-lines (mapv json-lines/->object records)
    :ecs (mapv ecs/->object records)
    :otel (when (seq records) (otel-logs/logs-document records))))

(defn logs
  "The log entries of `sink` (a bucket or a vector of entries) in `format`:
   :json-lines or :ecs give a vector of maps, one per entry; :otel gives an
   OTLP logs document, or nil when there are no entries. A bare vector has no
   bucket, so its records have no bucket fields and no trace ids."
  {:malli/schema [:=> [:cat LogSink ExportFormat] ExportData]}
  [sink format]
  (check-format! "export/logs" format)
  (-> sink
      (record/log-records (now))
      (render format)))

(defn errors
  "The errors of `sink` (a bucket or a vector of errors) in `format`, as for
   `logs`. Errors have no time of their own: they get the time of the export."
  {:malli/schema [:=> [:cat ErrorSink ExportFormat] ExportData]}
  [sink format]
  (check-format! "export/errors" format)
  (-> sink
      (record/error-records (now))
      (render format)))

(defn traces
  "The calls of `bucket` as an OTLP traces document: the root span (the
   bucket, status ERROR when it failed, an exception event per error), then
   a span per call wrap or fill recorded."
  {:malli/schema [:=> [:cat Bucket] :map]}
  [bucket]
  (let [bucket-errors (error-entry/errors-of bucket)
        failure (when (seq bucket-errors) (error-entry/describe-all bucket-errors))]
    (otel-traces/traces-document (record/identity-of bucket)
                          (record/walk-of bucket (now))
                          (mapv record/error-fields bucket-errors)
                          failure)))

(defn lines
  "Exported data as JSON lines: a vector of maps gives one line per map, a
   document (a map) one line, nil none."
  {:malli/schema [:=> [:cat ExportData] [:vector :string]]}
  [data]
  (cond
    (nil? data) []
    (map? data) [(json/write-string data)]
    :else (mapv json/write-string data)))

(defn text
  "Exported data as JSON lines, one string ending in a newline; \"\" for none."
  {:malli/schema [:=> [:cat ExportData] :string]}
  [data]
  (->> (lines data)
       (map (fn [line] (str line "\n")))
       (apply str)))

(defn print-traces
  "Write the traces of `bucket` (see `traces`), one JSON line.

   Options: :out :none | :stdout | :file | :both (default :both), and for
   files :dir (default out/<name> for a named bucket, else ./traces), :name
   and :timestamp? (default true), as for bucket.log/print. The file is
   <name>-traces.jsonl, or traces.jsonl without a name. Returns the bucket."
  {:malli/schema [:=> [:cat Bucket (keyword-options PrintOptions)] Bucket]}
  [bucket & args]
  (let [options (opts/keyword-args "export/print-traces" args)]
    (output/check-options! "export/print-traces" #{} options)
    (output/print-part! (str/join "\n" (lines (traces bucket))) options
                        {:bucket-name (:name bucket) :default-dir "traces"
                         :base (output/labeled-name (:name options) "traces")
                         :type "traces" :ext "jsonl"
                         :file-text (fn [text] (cond-> text (seq text) (str "\n")))})
    bucket))
