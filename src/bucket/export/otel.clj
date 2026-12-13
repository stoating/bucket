(ns bucket.export.otel
  "OpenTelemetry's JSON encoding of OTLP (the format of the collector's
   otlpjsonfile receiver and file exporter): records (bucket.export.record)
   as a logs document, and the calls of bucket.export.span as a traces
   document. Each document is one JSON object, written on one line.

   Log records have a severityNumber (debug 5, info 9, warning 13, error 17,
   critical 21), the message as body, and bucket's fields as attributes;
   errors use the semantic conventions' exception.* attributes. Spans are
   INTERNAL; a failed call has status ERROR with its description, and the
   entries logged inside a call are its events. Times are nanoseconds since
   the epoch, written as strings, as OTLP JSON does for 64-bit numbers."
  (:require [bucket.export.json-lines :as json-lines]))

(def ^:private severity-numbers
  {:debug 5 :info 9 :warning 13 :error 17 :critical 21})

(def ^:private span-kind-internal 1)

(def ^:private status-unset {:code 0})

(def ^:private status-error-code 2)

(def ^:private service-name
  "The service.name resource attribute: OpenTelemetry's name for a service
   that wasn't given one."
  "unknown_service")

(defn nanos
  "Epoch `millis` as OTLP JSON nanoseconds: a string."
  [millis]
  (str (* millis 1000000)))

(defn attribute
  "An OTLP key/value attribute; nil when the value is nil. Integers are
   written as strings, as OTLP JSON does for int64."
  [k v]
  (when (some? v)
    {:key k
     :value (if (integer? v)
              {:intValue (str v)}
              {:stringValue (str v)})}))

(defn- attributes
  "The attributes of `pairs` ([key value] …) whose values aren't nil."
  [pairs]
  (->> pairs
       (keep (fn [[k v]] (attribute k v)))
       vec))

(def ^:private resource
  {:attributes (attributes [["service.name" service-name]])})

(def ^:private scope
  {:name "bucket"})

;;; logs

(defn- record-attributes
  "bucket's fields, and an error's exception.* fields, as attributes."
  [{:keys [depth bucket source call error]}]
  (attributes [["bucket.id" (:id bucket)]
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
  [{:keys [time level message trace-id span-id] :as record}]
  (json-lines/object :timeUnixNano (nanos time)
                     :observedTimeUnixNano (nanos time)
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
  [records]
  {:resourceLogs [{:resource resource
                   :scopeLogs [{:scope scope
                                :logRecords (mapv log-record records)}]}]})

;;; traces

(defn- span-event
  "An entry logged inside a span, as a span event."
  [{:keys [time level message]}]
  {:timeUnixNano (nanos time)
   :name message
   :attributes (attributes [["log.level" (name level)]])})

(defn- exception-event
  "A bucket error, as the exception event of the root span."
  [time {:keys [type message stack-trace]}]
  {:timeUnixNano (nanos time)
   :name "exception"
   :attributes (attributes [["exception.type" type]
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
                     :startTimeUnixNano (nanos start)
                     :endTimeUnixNano (nanos end)
                     :attributes (attributes [["code.function" name]])
                     :events (mapv span-event events)
                     :status (status error)))

(defn- root-span
  "The bucket itself as the root span: its own events, an exception event
   per error, and status ERROR when it failed."
  [trace-id bucket-identity {:keys [span-id name start end events]} errors failure]
  (json-lines/object :traceId trace-id
                     :spanId span-id
                     :name name
                     :kind span-kind-internal
                     :startTimeUnixNano (nanos start)
                     :endTimeUnixNano (nanos end)
                     :attributes (attributes [["bucket.id" (:id bucket-identity)]
                                              ["bucket.name" (:name bucket-identity)]])
                     :events (into (mapv span-event events)
                                   (map (partial exception-event end))
                                   errors)
                     :status (status failure)))

(defn traces-document
  "The spans of a bucket as an OTLP traces document: the root span, then
   the calls in the order they started. `walked` is bucket.export.span/walk's
   result, `errors` the bucket's errors as export fields
   (bucket.export.record/error-fields), `failure` the description of why it
   failed, or nil."
  [bucket-identity walked errors failure]
  (let [trace-id (:trace-id walked)]
    {:resourceSpans [{:resource resource
                      :scopeSpans [{:scope scope
                                    :spans (into [(root-span trace-id bucket-identity (:root walked) errors failure)]
                                                 (map (partial call-span trace-id))
                                                 (:calls walked))}]}]}))
