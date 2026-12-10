(ns bucket.spouts.reserve
  "End-user facing spouts that complement `bucket.spouts` but are typically needed less often."
  (:require [bucket.core.type :as type]
            [bucket.spouts.helpers.transform :as transform]
            [util.opts :as opts]
            [util.output :as output]))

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
  [bucket & args]
  (let [{:keys [format out] :or {format :edn out :both} :as options} (opts/keyword-args "serialize-bucket" args)]
    (output/check-options! "serialize-bucket" #{:format} options)
    (opts/check-choice! "serialize-bucket" :format [:edn :json] format)
    (let [serialized (case format
                       :edn (transform/serialize-to-edn bucket)
                       :json (transform/serialize-to-json bucket))]
      (output/emit! out
                    (fn [] (println serialized))
                    (fn [] (apply transform/write-serialized-to-file serialized format
                                  (output/file-args options))))
      serialized)))

(defn summarize
  "Create a condensed summary of a bucket, keeping basic identifiers alongside derived stats."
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
                           :else :unknown)}
      (contains? bucket :name) (assoc :name (:name bucket)))))

(defn log-metrics
  "Timing and level metrics of a bucket's logs: the entry count, the count per
   level, the first and last timestamps and the span between them."
  [bucket]
  (let [logs (:logs bucket)
        times (map :time logs)
        levels (map :level logs)]
    {:total-logs (count logs)
     :log-levels (frequencies levels)
     :first-timestamp (first times)
     :last-timestamp (last times)
     :time-span (when (and (seq times) (> (count times) 1))
                  (- (last times) (first times)))}))

(defn- collect-entries
  "Every entry under `k` (:logs or :errors) of `buckets`, in bucket order,
   each tagged with :bucket (the id of the bucket it came from) unless it
   already records one."
  [k buckets]
  (vec (mapcat (fn [bucket] (type/tag (get bucket k) (:id bucket)))
               buckets)))

(defn collect-errors
  "All error entries of `buckets`, each tagged with :bucket (the id of the
   bucket it came from) unless it already records one."
  [buckets]
  (collect-entries :errors buckets))

(defn collect-logs
  "All log entries of `buckets`, in bucket order, each tagged with :bucket
   (the id of the bucket it came from) unless it already records one. Entries
   keep every key (:indent, :indent-next, ...). To combine the buckets
   themselves, use bucket/gather."
  [buckets]
  (collect-entries :logs buckets))
