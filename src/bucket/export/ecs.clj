(ns bucket.export.ecs
  "Records (bucket.export.record) in the Elastic Common Schema: one JSON
   object per log entry or error, with ECS's field names (dotted), which
   Elasticsearch and Kibana read as they are:

   - @timestamp, log.level, message, ecs.version, log.logger \"bucket\"
   - trace.id and span.id, to link the entry to its span
   - error.type, error.message, error.stack_trace on errors
   - bucket's own fields under bucket.*: bucket.id, bucket.name,
     bucket.source, bucket.depth, bucket.call.*, bucket.error.data, …"
  (:require [bucket.types :refer [ExportRecord]]
            [bucket.export.json-lines :as json-lines]))

(def ecs-version
  "The ECS version the field names follow."
  "8.11.0")

(defn ->object
  "One record as a JSON-ready ECS map."
  {:malli/schema [:=> [:cat ExportRecord] :map]}
  [{:keys [time level message depth bucket source trace-id span-id call error]}]
  (json-lines/object "@timestamp" (json-lines/iso-time time)
                     "log.level" (name level)
                     "message" message
                     "ecs.version" ecs-version
                     "log.logger" "bucket"
                     "trace.id" trace-id
                     "span.id" span-id
                     "error.type" (:type error)
                     "error.message" (:message error)
                     "error.stack_trace" (:stack-trace error)
                     "bucket.id" (:id bucket)
                     "bucket.name" (:name bucket)
                     "bucket.source" source
                     "bucket.depth" depth
                     "bucket.call.event" (some-> call
                                                 :event
                                                 name)
                     "bucket.call.function" (:fn call)
                     "bucket.call.error" (:error call)
                     "bucket.error.kind" (some-> error
                                                 :kind
                                                 name)
                     "bucket.error.data" (:data error)
                     "bucket.error.ex_data" (:ex-data error)))
