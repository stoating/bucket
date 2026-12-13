(ns bucket.export.json-lines
  "Records (bucket.export.record) as plain structured logs: one JSON object
   per log entry or error, snake_case keys, the time as ISO-8601 in UTC.

   {\"time\":\"2026-12-12T10:30:00.123Z\",\"level\":\"info\",\"message\":\"parsed pear:2\",
    \"depth\":0,\"bucket_id\":\"01…\",\"bucket_name\":\"order-7\",
    \"trace_id\":\"…\",\"span_id\":\"…\"}")

(defn iso-time
  "Epoch `millis` as ISO-8601 text in UTC: \"2026-12-12T10:30:00.123Z\"."
  [millis]
  (str (java.time.Instant/ofEpochMilli millis)))

(defn object
  "A map of the key/value pairs `kvs` (k1 v1 k2 v2 …) without those whose
   value is nil, keeping their order, so JSON written from it lists the
   keys as given."
  [& kvs]
  (->> kvs
       (partition 2)
       (remove (fn [[_ v]] (nil? v)))
       (apply concat)
       (apply array-map)))

(defn- call-object [{:keys [event error] fname :fn}]
  (object "event" (name event) "function" fname "error" error))

(defn- error-object [{:keys [kind type message stack-trace data ex-data]}]
  (object "kind" (some-> kind
                         name)
          "type" type
          "message" message
          "stack_trace" stack-trace
          "data" data
          "ex_data" ex-data))

(defn ->object
  "One record as a JSON-ready map."
  [{:keys [time level message depth bucket source trace-id span-id call error]}]
  (object "time" (iso-time time)
          "level" (name level)
          "message" message
          "depth" depth
          "bucket_id" (:id bucket)
          "bucket_name" (:name bucket)
          "from_bucket" source
          "trace_id" trace-id
          "span_id" span-id
          "call" (some-> call
                         call-object)
          "error" (some-> error
                          error-object)))
