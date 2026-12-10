(ns bucket.spouts.reserve
  "End-user facing spouts that complement `bucket.spouts` but are typically needed less often."
  (:require [bucket.spouts.helpers.transform :as transform]))

(defn serialize-bucket
  "Serialize a bucket to EDN or JSON, with secrets redacted, and output it.

  Options:
  - :format      :edn (default) | :json. EDN keeps log times as epoch millis
                 and exceptions as maps; JSON writes exceptions as their class
                 name, message and stack trace text
  - :out         :stdout (default) | :file | :both | :none
  - :dir         directory for the file (default .)
  - :name        base file name (default bucket)
  - :timestamp?  prefix the file name with a timestamp (default true)

  Returns the serialized string."
  [bucket & {:keys [format out dir name timestamp?]
             :or {format :edn
                  out :stdout
                  timestamp? true}}]
  (let [serialized (case format
                     :edn (transform/serialize-to-edn bucket)
                     :json (transform/serialize-to-json bucket)
                     (throw (ex-info "Unsupported format" {:format format :supported [:edn :json]})))]
    (case out
      :none nil
      :stdout (println serialized)
      :file (transform/write-serialized-to-file serialized format
                                      :dir dir
                                      :name name
                                      :timestamp? timestamp?)
      :both (do
              (println serialized)
              (transform/write-serialized-to-file serialized format
                                        :dir dir
                                        :name name
                                        :timestamp? timestamp?)))
    serialized))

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

(defn collect-metrics
  "Extract timing and performance metrics from bucket logs."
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

(defn collect-errors
  "All error entries of `buckets`, each tagged with :bucket (the id of the
   bucket it came from) unless it already records one."
  [buckets]
  (vec (for [b buckets
             e (:errors b)]
         (if (contains? e :bucket) e (assoc e :bucket (:id b))))))

(defn merge-into
  "Merge multiple buckets' logs into a single destination atom."
  ([buckets logs-ref]
   (merge-into buckets logs-ref 0))
  ([buckets logs-ref base-indent]
   (let [adjusted (->> buckets
                       (mapcat :logs)
                       (mapv (fn [{:keys [indent time level value]}]
                               {:indent (+ indent base-indent)
                                :time time
                                :level level
                                :value value})))
         values (mapv :value buckets)]
     (swap! logs-ref into adjusted)
     values)))
