(ns bucket.core
  "The Bucket data type and the machinery the monad operations are built on.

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

   Failing steps never throw: exceptions and misuse (a step that returns a
   non-bucket, joining a non-bucket) become :errors entries. Mistakes that can
   be detected up front (unknown options, invalid strategies, non-bucket
   arguments) throw immediately."
  (:require [bin.format :as format]
            [bin.opts :as opts]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as log-entry]
            [bucket.strategy :as strategy]
            [clj-ulid :as ulid]
            [clojure.string]))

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
  (boolean (seq (:errors bucket))))

(defn type-name
  "Class name of `x` for error messages (\"nil\" for nil)."
  [x]
  (if (nil? x) "nil" (.getName (class x))))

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

(defn interrupt?
  "True for Throwables that mean the thread was asked to stop."
  [t]
  (or (instance? InterruptedException t)
      (instance? java.nio.channels.ClosedByInterruptException t)))

(defn handle-throwable
  "Called with a caught Throwable `t`: rethrow it unless `catchable?`; after an
   interrupt, set the thread's interrupt flag again (catching the exception
   cleared it) so code further up still sees the request to stop; then return
   (handler t)."
  [t handler]
  (when-not (catchable? t)
    (throw t))
  (when (interrupt? t)
    (.interrupt (Thread/currentThread)))
  (handler t))

(defmacro try-catching
  "Evaluate `body`. If it throws, apply the failure rule (see `catchable?` and
   `handle-throwable`) and return (handler throwable)."
  [handler & body]
  `(try
     ~@body
     (catch Throwable t#
       (handle-throwable t# ~handler))))

;;; origin tagging

(defn tag
  "Set :bucket to `id` on entries that don't record an origin yet."
  [entries id]
  (mapv #(if (contains? % :bucket) % (assoc % :bucket id)) entries))

(defn untag-own
  "Drop :bucket from entries that belong to the bucket holding them."
  [bucket]
  (let [own? #(= (:bucket %) (:id bucket))
        clean (fn [entries] (mapv #(if (own? %) (dissoc % :bucket) %) entries))]
    (-> bucket
        (update :logs clean)
        (update :errors clean))))

;;; one bucket continuing with the result of a step

(defn absorb
  "Continue `outer` with the result `inner` of one of its steps: take inner's
   :value, add inner's :errors to outer's (outer has none unless the step ran
   on a failed bucket with :on-failure :continue), append inner's logs, combine
   meta with `meta-strategy`. Identity (:id, :name) stays outer's."
  [outer inner meta-strategy]
  (untag-own
   (-> outer
       (assoc :value (:value inner)
              :errors (into (vec (:errors outer)) (:errors inner))
              :meta (strategy/combine-meta meta-strategy [(:meta outer) (:meta inner)]))
       (update :logs into (:logs inner)))))

(defn call-step
  "Call (f x) for a step that must return a Bucket. Exceptions and non-bucket
   returns become a failed bucket instead of escaping. `op` names the caller."
  [op f x]
  (try-catching failure
    (let [ret (f x)]
      (if (bucket? ret)
        ret
        (failure {:message (str op ": the step must return a bucket (use grab), but it returned "
                                (type-name ret))})))))

(def ^:dynamic *log-skips?*
  "Default for :log-skip?: when a step is skipped because its bucket failed, a
   :warning log entry says so. Bind (or alter-var-root) to false to turn skip
   logs off everywhere; pass :log-skip? to override per call."
  true)

(defn- continue-if? [s]
  (and (vector? s) (= :continue-if (first s)) (= 2 (count s)) (ifn? (second s))))

(defn check-on-failure!
  [op s]
  (opts/check-choice! op :on-failure [:skip :continue] s continue-if? "[:continue-if pred]"))

(defn check-step-opts!
  "Validate a step's options: only keys in `allowed`, and valid :meta,
   :on-failure and :log-skip? values."
  [op allowed {:keys [meta on-failure log-skip?] :as options}]
  (opts/check! op allowed options)
  (when (contains? options :meta) (strategy/check-meta! op meta))
  (when (contains? options :on-failure) (check-on-failure! op on-failure))
  (when (contains? options :grab-args)
    (opts/check-choice! op :grab-args [:auto :never :always] (:grab-args options)))
  (doseq [k [:log-skip?]
          :when (and (contains? options k) (not (boolean? (get options k))))]
    (throw (ex-info (str op ": " k " must be true or false, got " (pr-str (get options k)))
                    {:option k :value (get options k)})))
  options)

(defn check-meta-opts!
  "Validate an options map that only accepts :meta."
  [op options]
  (check-step-opts! op #{:meta} options))

;;; failure handling

(defn proceed?
  "Should a step run on `bucket`, per its :on-failure strategy?
   - :skip               (default) only if the bucket has no errors
   - :continue           always: the step runs on the current value and the
                         existing errors are kept
   - [:continue-if pred] if there are no errors, or (pred errors) is truthy"
  [bucket on-failure]
  (or (not (failed? bucket))
      (= :continue on-failure)
      (and (continue-if? on-failure) (boolean ((second on-failure) (:errors bucket))))))

(defn- count-errors [n]
  (str n " error" (when (not= 1 n) "s")))

(defn skip
  "Return failed `bucket` with its step `f` (run by `op`) skipped; when
   `log-skip?`, a :warning log entry records the skip. `f` may also be the
   step's name as a string."
  [bucket op f log-skip?]
  (if log-skip?
    (log-entry/append bucket {:level :warning
                              :value (str "skipped " op " " (if (string? f) f (format/fn-name f)) ": the bucket has "
                                          (count-errors (count (:errors bucket))))})
    bucket))

(defn log-recovered
  "Append an :info log entry to `bucket` recording recovery from `errors`."
  [bucket errors]
  (log-entry/append bucket {:level :info
                            :value (str "recovered from " (count-errors (count errors)) ": "
                                        (clojure.string/join "; " (map error-entry/describe errors)))}))

;;; several buckets

(defn check-buckets!
  "Throw unless every element of `buckets` is a Bucket."
  [op buckets]
  (doseq [[i b] (map-indexed vector buckets)]
    (when-not (bucket? b)
      (throw (ex-info (str op ": argument " i " is not a bucket (" (type-name b)
                           "); wrap plain values with (bucket/grab x)")
                      {:index i :arg b})))))

(defn check-collect-opts!
  "Validate the options of `collect` (:logs, :meta, :errors)."
  [op {:keys [logs meta errors] :as options}]
  (opts/check! op #{:logs :meta :errors} options)
  (when (contains? options :logs) (strategy/check-logs! op logs))
  (when (contains? options :meta) (strategy/check-meta! op meta))
  (when (contains? options :errors) (strategy/check-errors! op errors))
  options)

(defn collect
  "Combine buckets into one new Bucket whose :value is the vector of their
   values. Every input is looked at; log and error entries are tagged with the
   id of the input they came from and combined per the strategies in
   `options` (see bucket.strategy). The result has a fresh :id and no :name."
  [op buckets {:keys [logs meta errors]
               :or {logs :concat meta :merge errors :collect}
               :as options}]
  (check-collect-opts! op options)
  (let [bs (vec buckets)]
    (check-buckets! op bs)
    {:id (ulid/ulid)
     :meta (strategy/combine-meta meta (map :meta bs))
     :value (mapv :value bs)
     :logs (strategy/combine-logs logs (map #(tag (:logs %) (:id %)) bs))
     :errors (strategy/combine-errors errors (map #(tag (:errors %) (:id %)) bs))}))

;;; calling plain functions on buckets (lift, wrap)

(defn grab-args
  "Turn call arguments into Buckets per `mode`:
   - :auto   grab each argument that isn't a Bucket; Buckets pass through. A
             plain map with :id, :logs and :errors counts as a Bucket.
   - :never  leave them as they are (non-buckets are rejected later)
   - :always grab every argument, Buckets included (they become values)"
  [op mode args]
  (case mode
    :auto (mapv #(if (bucket? %) % (make op {:value %})) args)
    :never (vec args)
    :always (mapv #(make op {:value %}) args)))

(defn combine-args
  "Combine argument buckets into one call bucket whose :value is the vector of
   their values. Like `collect`, but the result continues the first bucket: it
   keeps the first bucket's :id and :name. If any argument failed, the call
   bucket carries all their errors and a nil :value (the call won't happen).
   With no buckets, returns an empty call bucket."
  [op buckets options]
  (check-buckets! op buckets)
  (if (empty? buckets)
    (make op {:value []})
    (let [b0 (first buckets)
          g (collect op buckets options)]
      (untag-own (cond-> (assoc g :id (:id b0))
                   (contains? b0 :name) (assoc :name (:name b0))
                   (failed? g) (assoc :value nil))))))

(defn invoke
  "Apply plain `f` to the values of call bucket `call` (from `combine-args`).

   f may return a plain value (it becomes :value) or a Bucket (absorbed like a
   step: its value, errors and logs are taken, meta combined). When :catch? is
   true (default), exceptions become :errors."
  [f call {:keys [meta catch? op log-skip?] :or {meta :merge catch? true op "bucketize"}}]
  (if (failed? call)
    (skip call op f (if (some? log-skip?) log-skip? *log-skips?*))
    (let [run (fn []
                (let [ret (apply f (:value call))]
                  (if (bucket? ret)
                    (absorb call ret meta)
                    (assoc call :value ret))))]
      (if catch?
        (try-catching #(fail call %) (run))
        (run)))))
