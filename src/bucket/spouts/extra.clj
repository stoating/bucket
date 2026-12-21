(ns bucket.spouts.extra
  "End-user facing spouts that complement `bucket.spouts` but are typically needed less often."
  (:require [bucket.types :refer [Bucket Errors Logs SerializeOptions keyword-options]]
            [bucket.core.type :as type]
            [bucket.spouts.serialize :as serialize]
            [bucket.opts :as opts]
            [bucket.util.format :as format]
            [bucket.util.output :as output]))

(defn serialize-bucket
  "Serialize a bucket to EDN or JSON, with secrets redacted, and output it.

  Options:
  - :format      :edn (default) | :json. EDN keeps log times as epoch millis
                 and exceptions as maps; JSON writes exceptions as their class
                 name, message and stack trace text
  - :out         :both (default) | :stdout | :file | :none, as for the
                 print functions
  - :dir         directory for the file (default .)
  - :name        base file name (default bucket)
  - :timestamp?  prefix the file name with a timestamp (default true)

  Unknown options, an invalid :out and an unsupported :format throw.
  Returns the serialized string."
  {:malli/schema [:=> [:cat Bucket (keyword-options SerializeOptions)] :string]}
  [bucket & args]
  (let [{:keys [format] :or {format :edn} :as options} (opts/keyword-args "serialize-bucket" args)]
    (output/check-options! "serialize-bucket" #{:format} options)
    (opts/check-choice! "serialize-bucket" :format [:edn :json] format)
    (let [serialized (case format
                       :edn (serialize/serialize-to-edn bucket)
                       :json (serialize/serialize-to-json bucket))]
      (output/print-part! serialized options
                          {:announce "Bucket serialized to" :default-dir "."
                           :base (:name options) :type "bucket" :ext (name format)})
      serialized)))

(defn summarize
  "Create a condensed summary of a bucket, keeping basic identifiers alongside derived stats."
  {:malli/schema [:=> [:cat Bucket] :map]}
  [bucket]
  (let [{:keys [id meta errors logs value]} bucket]
    (cond-> {:id id
             :meta meta
             :log-count (count logs)
             :error-count (count errors)
             :value-type (cond
                           (nil? value) :nil
                           (string? value) :string
                           (number? value) :number
                           (boolean? value) :boolean
                           (map? value) :map
                           (vector? value) :vector
                           (seq? value) :seq
                           (set? value) :set
                           (keyword? value) :keyword
                           (symbol? value) :symbol
                           (inst? value) :inst
                           (fn? value) :function
                           :else :unknown)}
      (contains? bucket :name) (assoc :name (:name bucket)))))

(defn log-metrics
  "Timing and level metrics of a bucket's logs: the entry count, the count per
   level, the first and last timestamps (epoch millis, whatever the :time)
   and the span between them."
  {:malli/schema [:=> [:cat Bucket] :map]}
  [bucket]
  (let [logs (:logs bucket)
        times (map (comp format/time->millis :time) logs)
        levels (map :level logs)]
    {:total-logs (count logs)
     :log-levels (frequencies levels)
     :first-timestamp (first times)
     :last-timestamp (last times)
     :time-span (when (and (seq times) (> (count times) 1))
                  (- (last times) (first times)))}))

(defn- collect-entries
  "Every `k` entry of `buckets`, in order, tagged with its bucket's id."
  {:malli/schema [:=> [:cat [:enum :logs :errors] [:sequential Bucket]] [:vector :map]]}
  [k buckets]
  (vec (mapcat (partial type/tagged-entries k nil) buckets)))

(defn collect-errors
  "All error entries of `buckets`, each tagged with :bucket (the id of the
   bucket it came from) unless it already records one."
  {:malli/schema [:=> [:cat [:sequential Bucket]] Errors]}
  [buckets]
  (collect-entries :errors buckets))

(defn collect-logs
  "All log entries of `buckets`, in bucket order, each tagged with :bucket
   (the id of the bucket it came from) unless it already records one. Entries
   keep every key (:depth, :call, ...). To combine the buckets
   themselves, use bucket/gather."
  {:malli/schema [:=> [:cat [:sequential Bucket]] Logs]}
  [buckets]
  (collect-entries :logs buckets))
