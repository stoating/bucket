(ns bucket.spouts
  "Getting things out of a bucket:
   - spill      print parts of a bucket and, if asked, write them to files, optionally
                exit, return the value
   - pour-in    pour one bucket into another
   - drain-*    read one part of a bucket (value, logs, errors, meta, id,
                name, creation timestamp)
   Less common output (serialize, summarize, metrics) is in
   bucket.spouts.reserve."
  (:require [util.format :as format]
            [util.opts :as opts]
            [bucket.error.print :as error-print]
            [bucket.error.shape :as error-shape]
            [bucket.export :as export]
            [bucket.log.shape :as shape]
            [bucket.core.step :as step]
            [bucket.core.type :as type]
            [bucket.spouts.pour :as pour]
            [bucket.spouts.render :as render]
            [bucket.core.strategy :as strategy]
            [clj-ulid :as ulid]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.time Instant]))

;;; where spill writes files

(def ^:private path-keys
  #{:dir :name :timestamp?})

(defn path
  "The standard path function, for spill's :file :path: each part goes to
   <dir>/<timestamp>-<name>-<part>.<ext>.
   - :dir         the directory (default \".\", the working directory)
   - :name        the base of the file names (default the bucket's :name,
                  else its :id)
   - :timestamp?  start the file names with the time of the spill (default
                  true)"
  [& options]
  (let [{:keys [dir name timestamp?] :or {timestamp? true} :as given} (opts/keyword-args "spouts/path" options)]
    (opts/check! "spouts/path" path-keys given)
    (step/check-booleans! "spouts/path" [:timestamp?] given)
    (fn [{:keys [bucket part ext time]}]
      (let [base (or name (:name bucket) (:id bucket))]
        (str (or dir ".") "/"
             (when timestamp? (str (format/timestamp-text time) "-"))
             base "-" (clojure.core/name part) "." ext)))))

;;; spill's options

(def default-parts
  "The parts spill prints to stdout unless told otherwise."
  [:logs :errors :value])

(def ^:private destination-defaults
  {:stdout {:parts default-parts :format :text}
   :file {:parts [] :format :json-lines :path (path)}})

(def ^:private destination-keys
  {:stdout #{:parts :format}
   :file #{:parts :format :path}})

(def ^:private spill-options
  #{:stdout :file :log-fn :error-fn :error-exit :throw-on-nil?})

(def ^:private first-parts
  "The parts printed before any other key of the bucket, in this order."
  [:id :name :logs :meta :errors :value])

(def ^:private last-parts
  "The parts that aren't keys of the bucket, printed last: the whole bucket
   and its traces."
  [:bucket :traces])

(defn- part-order
  "Every part spill can print for `bucket`, in the order it prints them:
   `first-parts`, the bucket's other keys by name, then `last-parts`."
  [bucket]
  (let [own (set first-parts)
        others (->> (keys bucket)
                    (filter keyword?)
                    (remove own)
                    (sort-by str))]
    (concat first-parts others last-parts)))

(defn- destination
  "spill's `which` destination (:stdout or :file) as a map: `given` (a map,
   or a vector of parts) over its defaults."
  [which given]
  (merge (destination-defaults which)
         (cond
           (map? given) given
           (some? given) {:parts given})))

(defn- check-destination!
  "Throw unless `given`, spill's `which` option, is a vector of parts of
   `bucket` or a map of its keys with valid values."
  [bucket which given]
  (when (map? given)
    (opts/check! (str "spill " which) (destination-keys which) given))
  (let [{:keys [parts format] :as chosen} (destination which given)]
    (when-not (and (coll? parts) (not (map? parts)))
      (throw (ex-info (str "spill: " which " must be a vector of parts, such as "
                           (pr-str default-parts) ", or a map with :parts, got "
                           (type/type-name parts))
                      {:option which})))
    (doseq [part parts]
      (opts/check-choice! "spill" which (part-order bucket) part))
    (export/check-format! "spill" format :text)
    (when-not (ifn? (:path chosen (path)))
      (throw (ex-info (str "spill: :file :path must be a path function, such as (spouts/path :dir \"logs\"), got "
                           (type/type-name (:path chosen)))
                      {:option :path})))))

(defn- check-spill-opts!
  [bucket options]
  (opts/check! "spill" spill-options options)
  (doseq [which [:stdout :file]]
    (check-destination! bucket which (get options which)))
  (shape/check-log-fn! "spill" (:log-fn options))
  (error-shape/check-error-fn! "spill" (:error-fn options))
  (error-print/check-error-exit! "spill" (:error-exit options))
  options)

;;; printing and writing a part

(defn- to-stdout!
  [part text]
  (if (render/edn? part)
    (do (println (str "\n" (render/header part)))
        (print text)
        (flush))
    (when-not (str/blank? text)
      (println text))))

(defn- to-file!
  [part text file-path]
  (let [file (io/file file-path)]
    (some-> (.getParentFile file) .mkdirs)
    (spit file (cond-> text
                 (and (not (render/edn? part)) (seq text)) (str "\n")))
    (println (str (str/capitalize (name part)) " written to: " file-path))))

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
   - :throw-on-nil? throw when :value is nil (default false)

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

   Unknown options and parts throw."
  [bucket & args]
  (let [{:keys [log-fn error-fn error-exit throw-on-nil?]
         :or {throw-on-nil? false}
         :as options} (opts/keyword-args "spill" args)]
    (check-spill-opts! bucket options)
    (let [stdout (destination :stdout (:stdout options))
          file (destination :file (:file options))
          time (Instant/now)
          listed? (fn [chosen part] (some (partial = part) (:parts chosen)))
          text-for (fn [part chosen] (render/text part bucket (:format chosen) log-fn error-fn))]
      (doseq [part (part-order bucket)]
        (when-let [text (and (listed? stdout part) (text-for part stdout))]
          (to-stdout! part text))
        (when-let [text (and (listed? file part) (text-for part file))]
          (to-file! part text ((:path file) {:bucket bucket
                                             :part part
                                             :ext (render/extension part (:format file))
                                             :time time}))))
      (when (seq (:errors bucket))
        (error-print/exit! error-exit))
      (when (and throw-on-nil? (nil? (:value bucket)))
        (throw (ex-info (str "spill: the bucket's value is nil, but :throw-on-nil? is true. "
                             "Pass :throw-on-nil? false to allow a nil value.")
                        {:op :spill :throw-on-nil? true :id (:id bucket)})))
      (:value bucket))))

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