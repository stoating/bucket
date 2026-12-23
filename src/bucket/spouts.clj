(ns bucket.spouts
  "Getting things out of a bucket:
   - spill      print parts of a bucket and, if asked, write them to files, optionally
                exit, return the value
   - pour-in    pour one bucket into another
   - drain-*    read one part of a bucket (value, logs, errors, meta, id,
                name, creation timestamp)
   Less common output (serialize, summarize, metrics) is in
   bucket.spouts.extra.

   Reading on, top to bottom: each file is one level down.
   - bucket.spouts.destination  spill's options: what goes to stdout and
                                to files, in what order
   - bucket.spouts.path         the standard path function
   - bucket.spouts.throwing     the standard throw function, and what it
                                throws
   - bucket.spouts.emit         printing and writing each part
   - bucket.spouts.render       the text of one part
   - bucket.spouts.print        the whole bucket as text,
   - bucket.spouts.pour-in      the bucket pour-in returns
   - bucket.spouts.pour         how two values are poured together"
  (:require [bucket.types :refer [Bucket Errors Id Logs Meta PathFn PathOptions PourInOptions SpillOptions ThrowFn
                                 ThrowWhen keyword-options]]
            [bucket.opts :as opts]
            [bucket.error.print :as error-print]
            [bucket.core.options :as options]
            [bucket.core.type :as type]
            [bucket.spouts.destination :as destination]
            [bucket.spouts.emit :as emit]
            [bucket.spouts.path :as path]
            [bucket.spouts.pour-in :as pour-in]
            [bucket.spouts.throwing :as throwing]
            [clj-ulid :as ulid]))

(defn path
  "The standard path function, for spill's :file :path: each part goes to
   <dir>/<timestamp>-<name>-<part>.<ext>.
   - :dir         the directory (default \".\", the working directory)
   - :name        the base of the file names (default the bucket's :name,
                  else its :id)
   - :timestamp?  start the file names with the time of the spill (default
                  true)"
  {:malli/schema [:=> [:cat (keyword-options PathOptions)] PathFn]}
  [& options]
  (apply path/path options))

(defn throw-when
  "The standard throw function, for spill's :throw-fn: once the bucket is
   printed, it throws when the bucket has errors (:error: an ex-info
   describing them), when its value is nil (:nil), when either
   (:error-or-nil), or never (:never, and with no argument: spill's
   default). (spill b :throw-fn (spouts/throw-when :error))"
  {:malli/schema [:function
                  [:=> [:cat] ThrowFn]
                  [:=> [:cat ThrowWhen] ThrowFn]]}
  ([]
   (throwing/throw-when))
  ([when-to]
   (throwing/throw-when when-to)))

(def default-parts
  "The parts spill prints to stdout unless told otherwise."
  destination/default-parts)

(defn spill
  "Print parts of a bucket to stdout and, if asked, write them to files, then return
   its :value.

   Options:
   - :stdout        what is printed: a map of :parts (default
                    [:logs :errors :value]) and :format (default :text),
                    or just the vector of parts
   - :file          what is written to files, one per part: a map of :parts
                    (default [], no files), :format (default
                    :json-lines) and :path, a path function (default
                    (spouts/path): ./<timestamp>-<name>-<part>.<ext>),
                    or just the vector of parts
   - :log-fn        a log function, (fn [entries] entries-to-print): what of
                    the logs is printed, in every format and in the traces
                    (default (bucket.log/standard)). The bucket and its
                    :bucket part keep every entry
   - :error-fn      an error function, (fn [errors] errors-to-print): what
                    of the errors is printed, in every format and in the
                    traces (default (bucket.error/standard): at most 5 frames
                    of each stack trace)
   - :error-exit    when the bucket has errors, end the process with
                    System/exit and this status (0 to 255) once everything is
                    printed; nil (default) keeps running. Only in scripts
   - :throw-fn      a throw function, (fn [bucket] ...): what is done last,
                    once everything is printed; it throws to stop the caller
                    (default (spouts/throw-when): never). (spouts/throw-when
                    :error) throws when the bucket has errors, :nil when its
                    value is nil, :error-or-nil for either, so a script's
                    step stops there without ending the process

   The parts are the bucket's keys (:id, :name, :logs, :meta, :errors,
   :value, and any other key it has), :bucket (the whole bucket) and
   :traces (the calls wrap and fill recorded, as one OTLP traces JSON line;
   see bucket.export/traces). The formats are for logs and errors: :text,
   or :json-lines, :ecs, :otel (see bucket.export); the other parts are
   EDN. Errors are printed only when there are any. Whatever the vectors'
   order, parts are printed id, name, logs, meta, errors, value, the
   bucket's other keys, the whole bucket, traces; each to stdout, then to
   its file. Secrets are redacted everywhere.

   A path function takes {:bucket :part :ext :time} (`time`, the moment of
   the spill, the same for every part) and returns the file's path.

   (spill b)                                        ; logs, errors, value to stdout
   (spill b :file [:logs :errors :value])           ; and to files
   (spill b :stdout [:errors :value] :file [:logs :errors :traces])
   (spill b :file {:parts [:logs :errors] :format :ecs
                   :path (spouts/path :dir \"logs\" :name \"nightly\" :timestamp? false)})
   (spill b :log-fn (log/standard :limits {:max-lines 8}))
   (spill b :error-fn (error/standard :max-frames :all))
   (spill b :stdout [:logs :errors] :throw-fn (spouts/throw-when :error))

   Unknown options and parts throw."
  {:malli/schema [:=> [:cat Bucket (keyword-options SpillOptions)] :any]}
  [bucket & args]
  (let [{:keys [log-fn error-fn error-exit throw-fn]
         :or {throw-fn (throwing/throw-when)}
         :as given} (opts/keyword-args "spill" args)]
    (destination/check-spill-opts! bucket given)
    (emit/emit-parts! bucket
                      (destination/destination :stdout (:stdout given))
                      (destination/destination :file (:file given))
                      log-fn
                      error-fn)
    (when (seq (:errors bucket))
      (error-print/exit! error-exit))
    (throw-fn bucket)
    (:value bucket)))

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
   - :logs-fn    (default bucket.log/combine: from's logs then to's, history
                 the two share kept once) a function of from's log vector and
                 to's, e.g. bucket.log/chronological (see bucket.core.strategy)
   - :errors-fn  (default concat: both buckets' errors) a function of from's
                 error vector and to's
   - :meta-fn    (default merge, to's meta wins) a function of from's meta
                 and to's, returning the result's
   - :snapshot?  true: keep to's meta, and from's apart under
                 :previous-buckets {from-id from-meta} (default false; not
                 with :meta-fn)
   - :name       name for the result (default to-bucket's :name)

   Entries poured in from from-bucket record its id under :bucket. If either
   bucket failed, the values are not combined and :value is nil. An exception
   while combining becomes an error. Unknown options throw."
  {:malli/schema [:=> [:cat Bucket Bucket (keyword-options PourInOptions)] Bucket]}
  [to-bucket from-bucket & args]
  (let [given (->> (opts/keyword-args "pour-in" args)
                   pour-in/check-pour-in-opts!
                   (merge pour-in/defaults))]
    (options/check-buckets! "pour-in" [to-bucket from-bucket])
    (-> (pour-in/poured to-bucket from-bucket (pour-in/with-meta-fn given from-bucket))
        (pour-in/with-poured-value (:type given) from-bucket to-bucket)
        type/untag-own)))

(defn drain-logs
  "Extract just the logs vector from a bucket. Returns the :logs vector."
  {:malli/schema [:=> [:cat Bucket] Logs]}
  [bucket]
  (:logs bucket))

(defn drain-errors
  "Extract just the errors vector from a bucket. Returns the :errors vector."
  {:malli/schema [:=> [:cat Bucket] Errors]}
  [bucket]
  (:errors bucket))

(defn drain-value
  "Extract just the value from a bucket. Returns the :value value."
  {:malli/schema [:=> [:cat Bucket] :any]}
  [bucket]
  (:value bucket))

(defn drain-id
  "Extract just the ID from a bucket. Returns the :id value."
  {:malli/schema [:=> [:cat Bucket] Id]}
  [bucket]
  (:id bucket))

(defn drain-name
  "Extract just the name from a bucket. Returns the :name value, or nil when
   the bucket has no name."
  {:malli/schema [:=> [:cat Bucket] [:maybe :string]]}
  [bucket]
  (:name bucket))

(defn drain-timestamp
  "Extract the creation timestamp from a bucket's ULID. Returns milliseconds since epoch."
  {:malli/schema [:=> [:cat Bucket] :int]}
  [bucket]
  (ulid/ulid->timestamp (:id bucket)))

(defn drain-meta
  "Extract just the metadata map from a bucket. Returns the :meta map."
  {:malli/schema [:=> [:cat Bucket] Meta]}
  [bucket]
  (:meta bucket))