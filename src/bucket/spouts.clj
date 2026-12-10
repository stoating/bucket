(ns bucket.spouts
  "Getting things out of a bucket:
   - spill      print logs, meta and errors, optionally exit, return the value
   - pour-in    pour one bucket into another
   - drain-*    read one part of a bucket (value, logs, errors, meta, id,
                name, creation timestamp)
   Less common output (serialize, summarize, metrics) is in
   bucket.spouts.reserve."
  (:require [util.opts :as opts]
            [util.output :as output]
            [bucket :as bucket]
            [bucket.error :as error]
            [bucket.log :as log]
            [bucket.meta :as meta]
            [bucket.core.step :as step]
            [bucket.core.type :as type]
            [bucket.spouts.pour :as pour]
            [bucket.core.strategy :as strategy]
            [bucket.spouts.helpers.extract :as extract]
            [clj-ulid :as ulid]))

(defn- part-out
  "The output mode of one part of spill: its own option when given, else :out."
  [out own-out]
  (or own-out out))

(defn spill
  "Print a bucket's logs, meta and errors, optionally the whole bucket, and
   return its :value.

   Options (each output takes :none | :stdout | :file | :both):
   - :out           where logs, meta and errors go unless their own option
                    says otherwise (default :both). Does not affect
                    :bucket-out
   - :log-out       logs (default :out)
   - :meta-out      meta (default :out)
   - :error-out     errors, printed only when there are any (default :out)
   - :bucket-out    the whole bucket (default :none)
   - :exit          when the bucket has errors: :continue (default) | :success
                    | :fail. The last two end the process with System/exit
                    (status 0 or 1); only use them in scripts
   - :out-dir       directory for all files (default per output: out/<name>/
                    for a named bucket, else ./logs, ./meta, ./errors, ./bucket)
   - :require-value throw when :value is nil (default false)

   (spill b :out :stdout)                  ; logs, meta and errors to stdout
   (spill b :out :file :error-out :both)   ; all to file, errors also to stdout

   Files are named after the bucket's :name, or its :id when it has no name.
   Unknown options and an invalid :out throw."
  [bucket & {:keys [out log-out meta-out error-out bucket-out exit out-dir require-value]
             :or {out :both
                  bucket-out :none
                  exit :continue
                  require-value false}
             :as options}]
  (opts/check! "spill" #{:out :log-out :meta-out :error-out :bucket-out :exit :out-dir :require-value}
               (or options {}))
  (opts/check-choice! "spill" :out output/modes out)
  (let [name (or (:name bucket) (:id bucket))
        log-out (part-out out log-out)
        meta-out (part-out out meta-out)
        error-out (part-out out error-out)
        log-formatter (extract/output-formatter log-out log/print {:out log-out :dir out-dir :name name})
        meta-formatter (extract/output-formatter meta-out meta/print {:out meta-out :dir out-dir :name name})
        bucket-formatter (extract/output-formatter bucket-out bucket/print {:out bucket-out :dir out-dir :name name})
        error-formatter (extract/output-formatter error-out error/handle {:out error-out :dir out-dir :name name :exit exit})]
    (extract/spill-formatted bucket
                             :log-formatter log-formatter
                             :meta-formatter meta-formatter
                             :error-formatter error-formatter
                             :bucket-formatter bucket-formatter
                             :require-value require-value)))

(defn pour-in
  "Fill `to-bucket` with `from-bucket`: the first argument is the bucket being
   filled, so in a chain the threaded bucket is the one that continues.

   (-> order (pour-in shipping))   ; the order, with the shipping details poured in

   The result keeps to-bucket's :id and :name. In the combining rules below,
   from is the bucket poured in (usually the older one) and to is the one
   filled.

   Options:
   - :pour-type  how the values combine (see bucket.spouts.pour):
                   :auto (default) chosen by the values' types via the
                     bucket.spouts.pour/Pour protocol: a function is applied to the
                     to-value, maps merge, sequences concatenate, sets union,
                     nil gives the other value, anything else [from to]
                   :stir-in  (from-value to-value)
                   :gather   [from-value to-value]
                   :drop     to-value
                   (fn [from-value to-value] ...)
   - :logs       :concat (default) from's logs then to's, history the two
                 share kept once | :chronological | :take-first | :take-last |
                 :drop | [:keep-if pred] | fn (see bucket.core.strategy)
   - :errors     :collect (default) both buckets' errors | :take-first | fn
   - :meta-merge-type  :merge (default, to's meta wins) | :snapshot (to's meta,
                 with from's appended under :previous-buckets)
   - :new-name   name for the result

   Entries poured in from from-bucket record its id under :bucket. If either
   bucket failed, the values are not combined and :value is nil. An exception
   while combining becomes an error. Unknown options throw."
  [to-bucket from-bucket & {:keys [new-name meta-merge-type pour-type logs errors]
                            :or {meta-merge-type :merge
                                 pour-type :auto
                                 logs :concat
                                 errors :collect}
                            :as options}]
  (opts/check! "pour-in" #{:new-name :meta-merge-type :pour-type :logs :errors} (or options {}))
  (opts/check-choice! "pour-in" :pour-type pour/pour-types pour-type fn? "a function")
  (opts/check-choice! "pour-in" :meta-merge-type [:merge :snapshot] meta-merge-type)
  (strategy/check-logs! "pour-in" logs)
  (strategy/check-errors! "pour-in" errors)
  (step/check-buckets! "pour-in" [to-bucket from-bucket])
  (let [;; only entries from a different bucket get an origin tag, so strategies
        ;; (e.g. [:keep-if pred]) see the entries as they end up in the result
        tagged (fn [k b] (if (= (:id b) (:id to-bucket))
                           (vec (get b k))
                           (type/tag (get b k) (:id b))))
        name (or new-name (:name to-bucket))
        base (cond-> {:id (:id to-bucket)
                      :meta (if (= :snapshot meta-merge-type)
                              (pour/snapshot-meta from-bucket to-bucket)
                              (merge (:meta from-bucket) (:meta to-bucket)))
                      :value nil
                      :logs (->> [(tagged :logs from-bucket) (tagged :logs to-bucket)]
                                 (strategy/combine-logs logs)
                                 vec)
                      :errors (strategy/combine-errors errors [(tagged :errors from-bucket) (tagged :errors to-bucket)])}
               name (assoc :name name))
        result (if (type/failed? base)
                 base
                 (type/try-catching (fn [t] (type/fail base t))
                                    (fn [] (assoc base :value (pour/combine pour-type (:value from-bucket) (:value to-bucket))))))]
    (type/untag-own result)))

(defn drain-logs
  "Extract just the logs vector from a bucket. Returns the :logs vector."
  [bucket]
  (:logs bucket))

(defn drain-errors
  "Extract just the errors vector from a bucket. Returns the :errors vector."
  [bucket]
  (:errors bucket))

(defn drain-value
  "Extract just the value from a bucket. Returns the :value value."
  [bucket]
  (:value bucket))

(defn drain-id
  "Extract just the ID from a bucket. Returns the :id value."
  [bucket]
  (:id bucket))

(defn drain-name
  "Extract just the name from a bucket. Returns the :name value, or nil when
   the bucket has no name."
  [bucket]
  (:name bucket))

(defn drain-timestamp
  "Extract the creation timestamp from a bucket's ULID. Returns milliseconds since epoch."
  [bucket]
  (ulid/ulid->timestamp (:id bucket)))

(defn drain-meta
  "Extract just the metadata map from a bucket. Returns the :meta map."
  [bucket]
  (:meta bucket))