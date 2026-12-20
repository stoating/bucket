(ns bucket.export.otel.traces
  "A bucket's spans as an OTLP traces document: the bucket the root span,
   each traced call a child span, the entries logged inside a call its
   events. Used by bucket.export."
  (:require [bucket.export.json-lines :as json-lines]
            [bucket.export.otel.encoding :as encoding]))

(def ^:private span-kind-internal 1)

(def ^:private status-unset {:code 0})

(def ^:private status-error-code 2)

(defn- span-event
  "An entry logged inside a span, as a span event."
  [{:keys [time level message]}]
  {:timeUnixNano (encoding/nanos time)
   :name message
   :attributes (encoding/attributes [["log.level" (name level)]])})

(defn- exception-event
  "A bucket error, as the exception event of the root span."
  [time {:keys [type message stack-trace]}]
  {:timeUnixNano (encoding/nanos time)
   :name "exception"
   :attributes (encoding/attributes [["exception.type" type]
                            ["exception.message" message]
                            ["exception.stacktrace" stack-trace]])})

(defn- status
  "Span status: ERROR with `error` as its message, else UNSET."
  [error]
  (if error
    {:code status-error-code :message error}
    status-unset))

(defn- call-span
  "A traced call as an OTLP span."
  [trace-id {:keys [span-id parent-id name start end events error]}]
  (json-lines/object :traceId trace-id
                     :spanId span-id
                     :parentSpanId parent-id
                     :name name
                     :kind span-kind-internal
                     :startTimeUnixNano (encoding/nanos start)
                     :endTimeUnixNano (encoding/nanos end)
                     :attributes (encoding/attributes [["code.function" name]])
                     :events (mapv span-event events)
                     :status (status error)))

(defn- root-span
  "The bucket as the root span: its events, an exception event per error, ERROR when it failed."
  [trace-id bucket-identity {:keys [span-id name start end events]} errors failure]
  (json-lines/object :traceId trace-id
                     :spanId span-id
                     :name name
                     :kind span-kind-internal
                     :startTimeUnixNano (encoding/nanos start)
                     :endTimeUnixNano (encoding/nanos end)
                     :attributes (encoding/attributes [["bucket.id" (:id bucket-identity)]
                                              ["bucket.name" (:name bucket-identity)]])
                     :events (into (mapv span-event events)
                                   (map (partial exception-event end))
                                   errors)
                     :status (status failure)))

(defn traces-document
  "A bucket's spans as an OTLP traces document, from span/walk's result
   `walked`, its `errors` as export fields and its `failure` description."
  [bucket-identity walked errors failure]
  (let [trace-id (:trace-id walked)]
    {:resourceSpans [{:resource encoding/resource
                      :scopeSpans [{:scope encoding/scope
                                    :spans (into [(root-span trace-id bucket-identity (:root walked) errors failure)]
                                                 (map (partial call-span trace-id))
                                                 (:calls walked))}]}]}))
