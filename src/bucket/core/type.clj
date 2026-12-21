(ns bucket.core.type
  "The Bucket data type.

   A Bucket is a map:
     {:id \"<ulid>\"       ; always present
      :name \"...\"        ; only when given
      :meta {}
      :value <any>
      :logs [entry ...]    ; see bucket.log.entry
      :errors [entry ...]} ; see bucket.error.entry; non-empty means failed

   Log and error entries may carry :bucket, the id of the bucket they came from.
   An entry without :bucket belongs to the bucket holding it; :bucket is set
   when entries move into a different bucket (gather, multi-argument calls).

   Also here: what counts as a failure (`catchable?`, `attempt`). The
   machinery that runs steps on buckets lives in bucket.monad.run."
  (:require [bucket.types :refer [AttemptFn Attempted Bucket ErrorValue Id ThrowIf Thrown Thunk]]
            [bucket.opts :as opts]
            [bucket.error.entry :as error-entry]
            [clj-ulid :as ulid]))

(def bucket-keys
  "Options accepted when constructing a bucket."
  #{:value :logs :errors :meta :name})

(defn bucket?
  "True when `x` is a Bucket: a map carrying :id, :logs and :errors."
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (and (map? x)
       (contains? x :id)
       (contains? x :logs)
       (contains? x :errors)))

(defn failed?
  "True when the bucket's :errors vector is non-empty."
  {:malli/schema [:=> [:cat Bucket] :boolean]}
  [bucket]
  (-> bucket
      :errors
      seq
      boolean))

(defn make
  "A Bucket from an options map; unknown keys and malformed :meta, :logs, :errors throw."
  {:malli/schema [:=> [:cat :string :map] Bucket]}
  [fn-name {:keys [value logs errors meta name] :as options}]
  (opts/check! fn-name bucket-keys options)
  (when-not (or (nil? meta) (map? meta))
    (throw (ex-info (str fn-name ": :meta must be a map, got " (opts/type-name meta)) {:meta (opts/type-name meta)})))
  (when-not (or (nil? logs) (sequential? logs))
    (throw (ex-info (str fn-name ": :logs must be a vector of log entries, got " (opts/type-name logs)) {:logs (opts/type-name logs)})))
  (when-not (or (nil? errors) (sequential? errors))
    (throw (error-entry/not-a-vector-error fn-name errors)))
  (cond-> {:id (ulid/ulid)
           :meta (or meta {})
           :value value
           :logs (vec logs)
           :errors (error-entry/normalize errors)}
    (some? name) (assoc :name name)))

(defn fail
  "`bucket` failed: `errors` appended, normalized, and :value nil. With no
   errors, one :reported error with no message, as for nil, so it is failed."
  {:malli/schema [:=> [:cat Bucket [:* ErrorValue]] Bucket]}
  [bucket & errors]
  (-> bucket
      (assoc :value nil)
      (update :errors (fnil into []) (map error-entry/make (or (seq errors) [nil])))))

(defn failure
  "A fresh failed bucket carrying `errors` (with none, one as `fail` adds)."
  {:malli/schema [:=> [:cat [:* ErrorValue]] Bucket]}
  [& errors]
  (make "failure" {:errors (vec (or (seq errors) [nil]))}))

(defn caught-failure
  "A new failed bucket holding the caught exception `t` (:thrown, or :invalid when marked)."
  {:malli/schema [:=> [:cat Thrown] Bucket]}
  [t]
  (failure (error-entry/caught t)))

(defn fail-caught
  "`bucket` failed with `t`, an exception bucket caught (see `caught-failure`)."
  {:malli/schema [:=> [:cat Bucket Thrown] Bucket]}
  [bucket t]
  (fail bucket (error-entry/caught t)))

(defn catchable?
  "Should a Throwable from user code become a bucket error? All but
   VirtualMachineError and LinkageError, after which nothing can be trusted;
   StackOverflowError is caught, since the JVM is fine once the stack unwinds."
  {:malli/schema [:=> [:cat Thrown] :boolean]}
  [t]
  (or (instance? StackOverflowError t)
      (not (or (instance? VirtualMachineError t)
               (instance? LinkageError t)))))

(def ^:private closed-by-interrupt
  ;; Named, not imported: babashka doesn't include this class.
  "java.nio.channels.ClosedByInterruptException")

(defn interrupt?
  "True for Throwables that mean the thread was asked to stop."
  {:malli/schema [:=> [:cat Thrown] :boolean]}
  [t]
  (or (instance? InterruptedException t)
      (= closed-by-interrupt (.getName (class t)))))

(defn attempt
  "[value nil] from calling `thunk`, or [nil t] when it threw something
   `catchable?`. An interrupt's flag is set again, so callers still see it."
  {:malli/schema [:=> [:cat Thunk] Attempted]}
  [thunk]
  (try
    [(thunk) nil]
    (catch Throwable t
      (when-not (catchable? t)
        (throw t))
      (when (interrupt? t)
        (.interrupt (Thread/currentThread)))
      [nil t])))

(defn attempt-fn
  "`attempt` as :throw-if sets it: nil or true catch, false or any? catch
   nothing, a pred rethrows what it is truthy for."
  {:malli/schema [:=> [:cat [:maybe [:or :boolean ThrowIf]]] AttemptFn]}
  [throw-if]
  (cond
    (or (nil? throw-if) (true? throw-if)) attempt
    (or (false? throw-if) (= any? throw-if)) (fn [thunk] [(thunk) nil])
    :else (fn [thunk]
            (let [[_ failure :as outcome] (attempt thunk)]
              (if (and failure (first (attempt (fn [] (throw-if failure)))))
                (throw failure)
                outcome)))))

(defn tag
  "Set :bucket to `id` on entries that don't record an origin yet."
  {:malli/schema [:=> [:cat [:sequential :map] Id] [:vector :map]]}
  [entries id]
  (mapv (fn [entry] (if (contains? entry :bucket) entry (assoc entry :bucket id))) entries))

(defn tagged-entries
  "`bucket`'s `k` entries (:logs or :errors) as a vector, tagged with its
   id unless that is `own-id` (the bucket they end up in)."
  {:malli/schema [:=> [:cat [:enum :logs :errors] [:maybe Id] Bucket] [:vector :map]]}
  [k own-id bucket]
  (if (= own-id (:id bucket))
    (vec (get bucket k))
    (tag (get bucket k) (:id bucket))))

(defn untag-own
  "Drop :bucket from entries that belong to the bucket holding them."
  {:malli/schema [:=> [:cat Bucket] Bucket]}
  [bucket]
  (let [own? (fn [entry] (= (:bucket entry) (:id bucket)))
        clean (fn [entries] (mapv (fn [entry] (if (own? entry) (dissoc entry :bucket) entry)) entries))]
    (-> bucket
        (update :logs clean)
        (update :errors clean))))
