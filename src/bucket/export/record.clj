(ns bucket.export.record
  "A bucket's log entries and errors as neutral records, the shape every
   export format starts from:

   {:time     1765535400123          ; epoch millis
    :level    :info
    :message  \"parsed pear:2\"
    :depth    1
    :bucket   {:id \"01…\" :name \"order-7\"}  ; when exporting a bucket
    :source   \"01…\"                  ; the bucket the entry came from, when tagged
    :trace-id \"…\" :span-id \"…\"       ; the span the entry belongs to (bucket.export.span)
    :call     {:event :enter :fn \"f\"}  ; on the --> and <-- entries
    :error    {:type :message :stack-trace :data :ex-data}}  ; on error records

   Error records have no time of their own (errors aren't timestamped), so
   they get the time of the export. Error data is redacted and written as
   EDN text, as bucket's JSON serialization does: any Clojure value can be
   written that way. Log messages are strings made when the entry was
   logged, with secrets already hidden."
  (:require [bucket.error.entry :as error-entry]
            [bucket.error.protocol :as error-protocol]
            [bucket.export.span :as span]
            [bucket.log.protocol :as log-protocol]
            [bucket.log.secret :as secret]))

(defn- bucket-sink?
  "Is `sink` a whole bucket (not a bare vector of entries)?"
  [sink]
  (and (map? sink) (contains? sink :id)))

(defn identity-of
  "The bucket's id and name, or nil for a bare vector."
  [sink]
  (when (bucket-sink? sink)
    (cond-> {:id (:id sink)}
      (:name sink) (assoc :name (:name sink)))))

(defn walk-of
  "The span walk of `sink` (see bucket.export.span/walk), or nil for a bare
   vector, which has no trace."
  [sink now]
  (when (bucket-sink? sink)
    (span/walk (:id sink) (:name sink) (log-protocol/-current-logs sink) now)))

(defn- redacted-text
  "`value` with secrets redacted, as EDN text."
  [value]
  (-> value
      secret/redact
      pr-str))

(defn error-fields
  "What an error entry says, for export: :kind (:reported, :thrown, :invalid
   or :misuse), :type (the exception's class), :message, :stack-trace, :data and
   :ex-data; absent ones are left out."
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
  [record bucket-identity trace-id span-id]
  (cond-> record
    bucket-identity (assoc :bucket bucket-identity)
    trace-id (assoc :trace-id trace-id :span-id span-id)))

(defn log-records
  "One record per log entry of `sink` (a bucket or a vector of entries)."
  [sink now]
  (let [logs (log-protocol/-current-logs sink)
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
  "One record per error of `sink` (a bucket or a vector of errors), at time
   `now`. In a bucket they belong to its root span."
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
          (error-protocol/-current-errors sink))))
