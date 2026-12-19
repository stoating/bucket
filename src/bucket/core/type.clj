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
   machinery that runs steps on buckets lives in bucket.core.step."
  (:require [bucket.opts :as opts]
            [bucket.error.entry :as error-entry]
            [clj-ulid :as ulid]))

;;; the type

(def bucket-keys
  "Options accepted when constructing a bucket."
  #{:value :logs :errors :meta :name})

(defn bucket?
  "True when `x` is a Bucket: a map carrying :id, :logs and :errors."
  [x]
  (and (map? x)
       (contains? x :id)
       (contains? x :logs)
       (contains? x :errors)))

(defn failed?
  "True when the bucket's :errors vector is non-empty."
  [bucket]
  (-> bucket
      :errors
      seq
      boolean))

(defn type-name
  "Class name of `x` for error messages (\"nil\" for nil)."
  [x]
  (if (nil? x) "nil" (-> x
                         class
                         .getName)))

(defn make
  "Construct a Bucket from an options map (see `bucket-keys`). Unknown keys and
   malformed :meta, :logs or :errors throw. `fn-name` names the caller in
   error messages."
  [fn-name {:keys [value logs errors meta name] :as options}]
  (opts/check! fn-name bucket-keys options)
  (when-not (or (nil? meta) (map? meta))
    (throw (ex-info (str fn-name ": :meta must be a map, got " (type-name meta)) {:meta meta})))
  (when-not (or (nil? logs) (sequential? logs))
    (throw (ex-info (str fn-name ": :logs must be a vector of log entries, got " (type-name logs)) {:logs logs})))
  (cond-> {:id (ulid/ulid)
           :meta (or meta {})
           :value value
           :logs (vec logs)
           :errors (error-entry/normalize errors)}
    (some? name) (assoc :name name)))

(defn fail
  "Return `bucket` failed: `errors` appended (each normalized, see
   bucket.error.entry) and :value nil."
  [bucket & errors]
  (-> bucket
      (assoc :value nil)
      (update :errors (fnil into []) (map error-entry/make errors))))

(defn failure
  "A fresh failed bucket carrying `errors`."
  [& errors]
  (make "failure" {:errors (vec errors)}))

;;; what counts as a failure

(defn caught-failure
  "A new failed bucket holding `t`, an exception bucket caught: its entry's
   :kind is :thrown, or :invalid when `t` is marked as invalid data (see
   bucket.error.entry/caught)."
  [t]
  (failure (error-entry/caught t)))

(defn fail-caught
  "`bucket` failed with `t`, an exception bucket caught (see `caught-failure`)."
  [bucket t]
  (fail bucket (error-entry/caught t)))

(defn catchable?
  "Should a Throwable thrown by user code become a bucket error?

   Everything is caught except what means the JVM or the program itself is
   broken, which is rethrown:
   - VirtualMachineError (OutOfMemoryError, InternalError, ...): after these
     nothing can be trusted, not even recording the error
   - LinkageError (NoClassDefFoundError, ExceptionInInitializerError, ...): a
     broken classpath or a namespace that fails to load; every call would fail

   StackOverflowError is a VirtualMachineError but is caught: once the stack
   has unwound to the catch, the JVM is fine and the failure belongs to that
   one call. AssertionError (failed :pre/:post and `assert`) is caught too."
  [t]
  (or (instance? StackOverflowError t)
      (not (or (instance? VirtualMachineError t)
               (instance? LinkageError t)))))

(def ^:private closed-by-interrupt
  ;; Named, not imported: babashka doesn't include this class.
  "java.nio.channels.ClosedByInterruptException")

(defn interrupt?
  "True for Throwables that mean the thread was asked to stop."
  [t]
  (or (instance? InterruptedException t)
      (= closed-by-interrupt (.getName (class t)))))

(defn attempt
  "Call `thunk`: [value nil], or [nil throwable] when it threw something
   `catchable?` (anything else is rethrown). After an interrupt the thread's
   interrupt flag is set again (catching cleared it), so code further up
   still sees the request to stop.

   (let [[text failure] (attempt (fn [] (render x)))]
     (if failure ... ...))"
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
  "`attempt` as the :throw-if option `throw-if` sets it, a function of a thunk:
   - nil or true    catch as `attempt` does (the default)
   - false or any?  catch nothing
   - pred           rethrow a caught throwable when (pred throwable) is
                    truthy; a pred that throws counts as false"
  [throw-if]
  (cond
    (or (nil? throw-if) (true? throw-if)) attempt
    (or (false? throw-if) (= any? throw-if)) (fn [thunk] [(thunk) nil])
    :else (fn [thunk]
            (let [[_ failure :as outcome] (attempt thunk)]
              (if (and failure (first (attempt (fn [] (throw-if failure)))))
                (throw failure)
                outcome)))))

;;; origin tagging

(defn tag
  "Set :bucket to `id` on entries that don't record an origin yet."
  [entries id]
  (mapv (fn [entry] (if (contains? entry :bucket) entry (assoc entry :bucket id))) entries))

(defn untag-own
  "Drop :bucket from entries that belong to the bucket holding them."
  [bucket]
  (let [own? (fn [entry] (= (:bucket entry) (:id bucket)))
        clean (fn [entries] (mapv (fn [entry] (if (own? entry) (dissoc entry :bucket) entry)) entries))]
    (-> bucket
        (update :logs clean)
        (update :errors clean))))
