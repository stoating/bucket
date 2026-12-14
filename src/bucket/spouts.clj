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
            [bucket.export :as export]
            [util.defaults :as default]
            [bucket.log :as log]
            [bucket.meta :as meta]
            [bucket.core.step :as step]
            [bucket.core.type :as type]
            [bucket.spouts.part :as part]
            [bucket.spouts.pour :as pour]
            [bucket.core.strategy :as strategy]
            [bucket.spouts.formatter :as formatter]
            [clj-ulid :as ulid]))

(defn- part-out
  "The output mode of one part of spill: its own option when given, else :out."
  [out own-out]
  (or own-out out))

(defn- file-options
  "The file options spill passes on to each print function: :dir and
   :timestamp? as given (nil leaves the print function's default), and :name,
   which defaults to the bucket's :name, else its :id."
  [bucket {:keys [dir name timestamp?]}]
  {:dir dir
   :name (or name (:name bucket) (:id bucket))
   :timestamp? timestamp?})

(def ^:private spill-options
  "The options spill takes."
  #{:out :value-out :log-out :error-out :meta-out :id-out :name-out :bucket-out :trace-out
    :exit :dir :name :timestamp? :require-value :format :spacing})

(defn- check-spill-opts!
  "Validate spill's `options`: only known keys, and valid `out`, `format`
   and `spacing` (their values with defaults applied). The per-part outputs
   and :exit are checked by the print functions spill calls. Returns
   `options`."
  [options out format spacing]
  (opts/check! "spill" spill-options options)
  (opts/check-choice! "spill" :out output/modes out)
  (export/check-format! "spill" format :text)
  (log/check-spacing! "spill" spacing)
  options)

(defn- part-printer
  "A formatter for spill that prints one part with `print-fn` per output
   `mode`, passing spill's `file-options` and the keyword options `extra`;
   nil for :none."
  [file-options mode print-fn & extra]
  (formatter/output-formatter mode print-fn (apply assoc file-options :out mode extra)))

(defn spill
  "Print a bucket's value, logs and errors, and any other part you ask for,
   then return its :value.

   Each output option takes :none | :stdout | :file | :both:
   - :out           where the value, logs and errors go unless their own
                    option says otherwise (default :both)
   - :value-out     the value (default :out)
   - :log-out       logs (default :out)
   - :error-out     errors, printed only when there are any (default :out)
   - :meta-out      meta (default :none)
   - :id-out        the id (default :none)
   - :name-out      the name (default :none)
   - :bucket-out    the whole bucket (default :none)
   - :trace-out     the calls wrap and fill recorded, as OpenTelemetry spans:
                    one OTLP traces document, a JSON line (default :none; see
                    bucket.export/traces)
   :out never turns on meta, id, name, the whole bucket or the traces: set
   their own options for those.

   Other options:
   - :format        how logs and errors are written: :text (default, as
                    bucket.log/print and bucket.error/handle print them) |
                    :json-lines | :ecs | :otel (structured, see
                    bucket.export); files get the .jsonl extension. The other
                    parts are unchanged: with :out :stdout, add :value-out
                    :none for output that is only JSON lines
   - :spacing       spaces per nesting level in the text log lines (default 4):
                    a traced call's body is one level deeper than its --> line
   - :exit          when the bucket has errors: :continue (default) | :success
                    | :fail. The last two end the process with System/exit
                    (status 0 or 1); only use them in scripts
   - :dir           directory for all files (default per output: out/<name>/
                    for a named bucket, else ./value, ./logs, ./errors, ./meta,
                    ./id, ./name, ./bucket)
   - :name          base file name (default the bucket's :name, else its :id)
   - :timestamp?    prefix file names with a timestamp (default true)
   - :require-value throw when :value is nil (default false)

   (spill b :out :stdout)                     ; value, logs and errors to stdout
   (spill b :out :file :error-out :both)      ; all to file, errors also to stdout
   (spill b :id-out :stdout :meta-out :both)  ; also the id, and the meta
   (spill b :out :file :format :ecs)          ; logs and errors as ECS JSON lines
   (spill b :trace-out :file)                 ; also the calls, as OpenTelemetry spans

   Parts are printed in the order id, name, logs, meta, errors, value, whole
   bucket, traces. :dir, :name and :timestamp? mean what they mean for bucket/print,
   bucket.log/print, bucket.meta/print and bucket.error/handle, which spill
   calls. Unknown options and an invalid :out throw."
  [bucket & args]
  (let [{:keys [out value-out log-out error-out meta-out id-out name-out bucket-out trace-out
                exit require-value format spacing]
         :or {out :both
              meta-out :none
              id-out :none
              name-out :none
              bucket-out :none
              trace-out :none
              exit :continue
              require-value false
              format :text
              spacing default/spacing}
         :as options} (opts/keyword-args "spill" args)]
    (check-spill-opts! options out format spacing)
    (let [printer (partial part-printer (file-options bucket options))]
      (formatter/spill-formatted bucket
                                 :id-formatter (printer id-out (partial part/print :id))
                                 :name-formatter (printer name-out (partial part/print :name))
                                 :log-formatter (printer (part-out out log-out) log/print :format format :spacing spacing)
                                 :meta-formatter (printer meta-out meta/print)
                                 :error-formatter (printer (part-out out error-out) error/handle :exit exit :format format)
                                 :value-formatter (printer (part-out out value-out) (partial part/print :value))
                                 :bucket-formatter (printer bucket-out bucket/print)
                                 :trace-formatter (printer trace-out export/print-traces)
                                 :require-value require-value))))

(def ^:private pour-in-defaults
  "pour-in's options when not given."
  {:type :auto
   :meta :merge
   :logs :concat
   :errors :collect})

(defn- check-pour-in-opts!
  "Validate pour-in's options: only known keys, and valid :type, :meta,
   :logs and :errors. Returns `options`."
  [{:keys [meta logs errors] :as options}]
  (opts/check! "pour-in" #{:name :meta :type :logs :errors} options)
  (when (contains? options :type)
    (opts/check-choice! "pour-in" :type pour/pour-types (:type options) fn? "a function"))
  (when (contains? options :meta) (strategy/check-meta! "pour-in" meta [:snapshot]))
  (when (contains? options :logs) (strategy/check-logs! "pour-in" logs))
  (when (contains? options :errors) (strategy/check-errors! "pour-in" errors))
  options)

(defn- entries-into
  "The `k` entries (:logs or :errors) of `bucket` as they go into the result
   of pouring into `to-bucket`: tagged with bucket's id when it is a
   different bucket, so strategies (e.g. [:keep-if pred]) see the entries as
   they end up in the result."
  [to-bucket k bucket]
  (if (= (:id bucket) (:id to-bucket))
    (vec (get bucket k))
    (type/tag (get bucket k) (:id bucket))))

(defn- poured
  "The result of pouring `from-bucket` into `to-bucket`, before the values
   are combined: to-bucket's :id, the :name option or to-bucket's, and both
   buckets' meta, logs and errors combined per the options. :value is nil."
  [to-bucket from-bucket {:keys [name meta logs errors]}]
  (let [entries (fn [k] (mapv (partial entries-into to-bucket k) [from-bucket to-bucket]))
        result-name (or name (:name to-bucket))]
    (cond-> {:id (:id to-bucket)
             :meta (pour/combine-meta meta from-bucket to-bucket)
             :value nil
             :logs (->> (entries :logs)
                        (strategy/combine-logs logs)
                        vec)
             :errors (strategy/combine-errors errors (entries :errors))}
      result-name (assoc :name result-name))))

(defn- with-poured-value
  "`result` holding the values of `from-bucket` and `to-bucket` combined per
   `pour-type`, unless it failed (then its value stays nil). An exception
   while combining fails it."
  [result pour-type from-bucket to-bucket]
  (if (type/failed? result)
    result
    (type/try-catching (partial type/fail-caught result)
                       (fn [] (assoc result :value (pour/combine pour-type (:value from-bucket) (:value to-bucket)))))))

(defn pour-in
  "Fill `to-bucket` with `from-bucket`: the first argument is the bucket being
   filled, so in a chain the threaded bucket is the one that continues.

   (-> order (pour-in shipping))   ; the order, with the shipping details poured in

   The result keeps to-bucket's :id and :name. In the combining rules below,
   from is the bucket poured in (usually the older one) and to is the one
   filled.

   Options:
   - :type       the type of pour, how the values combine (see
                 bucket.spouts.pour):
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
   - :meta       :merge (default, to's meta wins) | :take-first | :take-last |
                 [:take-if pred] | fn, as for gather, over [from-meta to-meta] |
                 :snapshot (to's meta, with from's appended under
                 :previous-buckets)
   - :name       name for the result (default to-bucket's :name)

   Entries poured in from from-bucket record its id under :bucket. If either
   bucket failed, the values are not combined and :value is nil. An exception
   while combining becomes an error. Unknown options throw."
  [to-bucket from-bucket & args]
  (let [options (->> (opts/keyword-args "pour-in" args)
                     check-pour-in-opts!
                     (merge pour-in-defaults))]
    (step/check-buckets! "pour-in" [to-bucket from-bucket])
    (-> (poured to-bucket from-bucket options)
        (with-poured-value (:type options) from-bucket to-bucket)
        type/untag-own)))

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