(ns bucket.export.otel.logs
  "Records as an OTLP logs document (what the collector's otlpjsonfile
   receiver reads), one JSON object on one line. Used by bucket.export."
  (:require [bucket.types :refer [ExportRecord]]
            [bucket.export.json-lines :as json-lines]
            [bucket.export.otel.encoding :as encoding]))

(def ^:private severity-numbers
  {:debug 5 :info 9 :warning 13 :error 17 :critical 21})

(defn- record-attributes
  "bucket's fields, and an error's exception.* fields, as attributes."
  {:malli/schema [:=> [:cat ExportRecord] [:vector :map]]}
  [{:keys [depth bucket source call error]}]
  (encoding/attributes [["bucket.id" (:id bucket)]
               ["bucket.name" (:name bucket)]
               ["bucket.source" source]
               ["bucket.depth" depth]
               ["code.function" (:fn call)]
               ["bucket.call.event" (some-> call
                                            :event
                                            name)]
               ["bucket.call.error" (:error call)]
               ["exception.type" (:type error)]
               ["exception.message" (:message error)]
               ["exception.stacktrace" (:stack-trace error)]
               ["bucket.error.kind" (some-> error
                                            :kind
                                            name)]
               ["bucket.error.data" (:data error)]
               ["bucket.error.ex_data" (:ex-data error)]]))

(defn log-record
  "One record as an OTLP log record."
  {:malli/schema [:=> [:cat ExportRecord] :map]}
  [{:keys [time level message trace-id span-id] :as record}]
  (json-lines/object :timeUnixNano (encoding/nanos time)
                     :observedTimeUnixNano (encoding/nanos time)
                     :severityNumber (severity-numbers level)
                     :severityText (-> level
                                       name
                                       .toUpperCase)
                     :body {:stringValue message}
                     :attributes (record-attributes record)
                     :traceId trace-id
                     :spanId span-id))

(defn logs-document
  "Records as an OTLP logs document."
  {:malli/schema [:=> [:cat [:sequential ExportRecord]] :map]}
  [records]
  {:resourceLogs [{:resource encoding/resource
                   :scopeLogs [{:scope encoding/scope
                                :logRecords (mapv log-record records)}]}]})
