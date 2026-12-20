(ns bucket.export.record
  "A bucket's log entries and errors as neutral records, the shape every
   export format starts from:

   {:time 1765535400123 :level :info :message \"parsed pear:2\" :depth 1
    :bucket {:id :name} :source \"01…\" :trace-id \"…\" :span-id \"…\"
    :call {:event :enter :fn \"f\"} :error {:type :message :stack-trace :data :ex-data}}

   Errors have no time of their own: they get the export's."
  (:require [bucket.types :refer [BucketIdentity ErrorEntry ErrorFields ErrorSink ExportRecord LogSink SpanWalk]]
            [bucket.error.entry :as error-entry]
            [bucket.export.span :as span]
            [bucket.log.entry :as log-entry]
            [bucket.log.secret :as secret]))

(defn- bucket-sink?
  "Is `sink` a whole bucket (not a bare vector of entries)?"
  {:malli/schema [:=> [:cat :any] :boolean]}
  [sink]
  (and (map? sink) (contains? sink :id)))

(defn identity-of
  "The bucket's id and name, or nil for a bare vector."
  {:malli/schema [:=> [:cat :any] [:maybe BucketIdentity]]}
  [sink]
  (when (bucket-sink? sink)
    (cond-> {:id (:id sink)}
      (:name sink) (assoc :name (:name sink)))))

(defn walk-of
  "The span walk of `sink`, or nil for a bare vector, which has no trace."
  {:malli/schema [:=> [:cat :any :int] [:maybe SpanWalk]]}
  [sink now]
  (when (bucket-sink? sink)
    (span/walk (:id sink) (:name sink) (log-entry/logs-of sink) now)))

(defn- redacted-text
  "`value` with secrets redacted, as EDN text."
  {:malli/schema [:=> [:cat :any] :string]}
  [value]
  (-> value
      secret/redact
      pr-str))

(defn error-fields
  "What an error entry says, for export: :kind, :type, :message, :stack-trace, :data, :ex-data."
  {:malli/schema [:=> [:cat ErrorEntry] ErrorFields]}
  [{:keys [kind exception data] :as error}]
  (let [ex-data (some->> exception
                         (error-entry/exception-data error))]
    (cond-> {:message (if exception
                        (error-entry/exception-message error exception)
                        (error-entry/describe error))}
      kind (assoc :kind kind)
      exception (assoc :type (.getName (class exception))
                       :stack-trace (error-entry/stacktrace error))
      (some? data) (assoc :data (redacted-text data))
      (seq ex-data) (assoc :ex-data (redacted-text ex-data)))))

(defn- with-place
  "`record` with the bucket's identity and its trace and span ids."
  {:malli/schema [:=> [:cat :map [:maybe BucketIdentity] [:maybe :string] [:maybe :string]] :map]}
  [record bucket-identity trace-id span-id]
  (cond-> record
    bucket-identity (assoc :bucket bucket-identity)
    trace-id (assoc :trace-id trace-id :span-id span-id)))

(defn log-records
  "One record per log entry of `sink` (a bucket or a vector of entries)."
  {:malli/schema [:=> [:cat LogSink :int] [:vector ExportRecord]]}
  [sink now]
  (let [logs (log-entry/logs-of sink)
        bucket-identity (identity-of sink)
        walked (walk-of sink now)]
    (mapv (fn [entry owner]
            (-> {:time (:time entry)
                 :level (:level entry)
                 :message (:value entry)
                 :depth (:depth entry 0)}
                (cond->
                  (:bucket entry) (assoc :source (:bucket entry))
                  (:call entry) (assoc :call (:call entry)))
                (with-place bucket-identity (:trace-id walked) owner)))
          logs
          (or (:owners walked) (repeat nil)))))

(defn error-records
  "One record per error of `sink`, at time `now`, belonging to the root span."
  {:malli/schema [:=> [:cat ErrorSink :int] [:vector ExportRecord]]}
  [sink now]
  (let [bucket-identity (identity-of sink)
        walked (walk-of sink now)]
    (mapv (fn [error]
            (-> {:time now
                 :level :error
                 :message (error-entry/describe error)
                 :error (error-fields error)}
                (cond->
                  (:bucket error) (assoc :source (:bucket error)))
                (with-place bucket-identity (:trace-id walked) (get-in walked [:root :span-id]))))
          (error-entry/errors-of sink))))
