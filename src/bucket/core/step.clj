(ns bucket.core.step
  "Running steps on Buckets: the machinery bucket.core.monad and bucket.wrap
   are built on.

   Failing steps never throw: exceptions and misuse (a step that returns a
   non-bucket, joining a non-bucket) become :errors entries. Mistakes that can
   be detected up front (unknown options, invalid strategies, non-bucket
   arguments) throw immediately."
  (:require [util.format :as format]
            [util.opts :as opts]
            [bucket.core.strategy :as strategy]
            [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as log-entry]
            [clj-ulid :as ulid]
            [clojure.string]))

(declare attempt-fn)

;;; one bucket continuing with the result of a step

(defn absorb
  "Continue `outer` with the result `inner` of one of its steps: take inner's
   :value, add inner's :errors to outer's (outer has none unless the step ran
   on a failed bucket with :on-failure :continue), append inner's logs, combine
   meta with `meta-strategy`. Identity (:id, :name) stays outer's."
  [outer inner meta-strategy]
  (-> outer
      (assoc :value (:value inner)
             :errors (-> outer
                         :errors
                         vec
                         (into (:errors inner)))
             :meta (strategy/combine-meta meta-strategy [(:meta outer) (:meta inner)]))
      (update :logs into (:logs inner))
      type/untag-own))

(defn require-bucket
  "`ret` when it is a Bucket, else a failure naming the step `f` of `op`
   that returned something else, and how to make a plain function a step."
  [op f ret]
  (if (type/bucket? ret)
    ret
    (type/failure (error-entry/misuse (str op ": " (format/fn-name f) " returned " (type/type-name ret)
                                           ", not a bucket. A step must return a bucket: make a plain"
                                           " function a step with b/step or b/wrap")))))

(defn call-step
  "Call (f x) for a step that must return a Bucket. Exceptions (all, or as
   `throw-if` lets through, see `attempt-fn`) and non-bucket returns become
   a failed bucket instead of escaping. `op` names the caller."
  ([op f x] (call-step op f x nil))
  ([op f x throw-if]
   (let [[ret failure] ((attempt-fn throw-if) (fn [] (f x)))]
     (if failure
       (type/caught-failure failure)
       (require-bucket op f ret)))))

(defn- continue-if? [s]
  (and (vector? s) (= :continue-if (first s)) (= 2 (count s)) (ifn? (second s))))

(defn check-on-failure!
  "Throw unless `s` is a valid :on-failure value: :skip, :continue or
   [:continue-if pred]."
  [op s]
  (opts/check-choice! op :on-failure [:skip :continue] s continue-if? "[:continue-if pred]"))

(defn check-throw-if!
  "Throw unless `pred`, a :throw-if option, is a function (or a var holding
   one). A keyword is refused even though it can be called: (:fatal? e) on
   an exception is always nil, so nothing would ever be thrown."
  [op pred]
  (when-not (or (fn? pred) (var? pred))
    (throw (ex-info (str op ": :throw-if must be a function of the exception, such as any? to "
                         "let every exception through, got " (type/type-name pred))
                    {:option :throw-if :value pred})))
  pred)

(defn attempt-fn
  "How a call is run for the :throw-if option `throw-if`: a function of a
   thunk returning [value nil], or [nil throwable] when the thunk threw and
   the throwable is caught.
   - nil   catch every exception (bucket.core.type/attempt: everything but
           what means the JVM itself is broken): the default
   - pred  let it propagate when (pred throwable) is truthy, else catch it;
           a pred that throws counts as false, so the original failure is
           caught. any? lets everything propagate.
   bucket.core.monad's :catch? true and false mean nil and any?."
  [throw-if]
  (cond
    (or (nil? throw-if) (true? throw-if)) type/attempt
    (or (false? throw-if) (= any? throw-if)) (fn [thunk] [(thunk) nil])
    :else (fn [thunk]
            (let [[_ failure :as outcome] (type/attempt thunk)]
              (if (and failure (first (type/attempt (fn [] (throw-if failure)))))
                (throw failure)
                outcome)))))

(defn check-booleans!
  "Throw when any of the options `ks` is given with a value that isn't true
   or false."
  [op ks options]
  (doseq [k ks
          :when (and (contains? options k) (not (boolean? (get options k))))]
    (throw (ex-info (str op ": " k " must be true or false, got " (pr-str (get options k)))
                    {:option k :value (get options k)}))))

(defn- fail-fast-conflict-message
  "Why :fail-fast? can't be combined with the options `conflicting`."
  [op conflicting]
  (str op ": :fail-fast? true stops at the first failure like the plain monad, "
       "so it can't be combined with " (clojure.string/join ", " conflicting)))

(defn check-fail-fast!
  "Throw when :fail-fast? is true together with any of `vanilla-excludes`:
   options that only apply when every input is looked at, which the plain
   monad doesn't do."
  [op options vanilla-excludes]
  (let [conflicting (->> vanilla-excludes
                         (filter (partial contains? options))
                         sort)]
    (when (and (true? (:fail-fast? options)) (seq conflicting))
      (throw (ex-info (fail-fast-conflict-message op conflicting)
                      {:fn op :options (vec conflicting)})))))

(defn check-step-opts!
  "Validate a step's options: only keys in `allowed`, and valid :meta,
   :on-failure, :grab-args and :fail-fast? values."
  [op allowed {:keys [meta on-failure] :as options}]
  (opts/check! op allowed options)
  (when (contains? options :meta) (strategy/check-meta! op meta))
  (when (contains? options :on-failure) (check-on-failure! op on-failure))
  (when (contains? options :grab-args)
    (opts/check-choice! op :grab-args [:auto :never :always] (:grab-args options)))
  (check-booleans! op [:fail-fast?] options)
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
  (or (not (type/failed? bucket))
      (= :continue on-failure)
      (and (continue-if? on-failure) (boolean ((second on-failure) (:errors bucket))))))

(defn- count-errors [n]
  (str n " error" (when (not= 1 n) "s")))

(defn- step-name
  "The name of step `f`: a function named per util.format/fn-name, or a name."
  [f]
  (if (string? f) f (format/fn-name f)))

(defn skip-message
  "Text of the :warning logged when `op` skips step `f` because `bucket`
   failed. `f` is a function (named per util.format/fn-name) or a name."
  [bucket op f]
  (str "skipped " op " " (step-name f)
       ": the bucket has " (-> bucket
                               :errors
                               count
                               count-errors)))

(defn skip
  "Return failed `bucket` with its step `f` (run by `op`) skipped; when
   `log-skip?`, a :warning log entry of :kind :skip records the skip. `f` may
   also be the step's name as a string. Every operation logs its skips; only
   the bare monad and the internals of wrap don't, so the monad laws hold."
  [bucket op f log-skip?]
  (if log-skip?
    (log-entry/append bucket {:level :warning
                              :kind :skip
                              :fn (step-name f)
                              :value (skip-message bucket op f)})
    bucket))

(defn log-recovered
  "Append an :info log entry to `bucket` recording recovery from `errors`."
  [bucket errors]
  (let [descriptions (->> errors
                          (map error-entry/describe)
                          (clojure.string/join "; "))]
    (log-entry/append bucket {:level :info
                              :value (str "recovered from " (count-errors (count errors))
                                          ": " descriptions)})))

;;; several buckets

(defn check-buckets!
  "Throw unless every element of `buckets` is a Bucket. The message counts
   arguments from 1; ex-data's :index counts from 0."
  [op buckets]
  (doseq [[i b] (map-indexed vector buckets)]
    (when-not (type/bucket? b)
      (throw (ex-info (str op ": argument " (inc i) " is not a bucket (" (type/type-name b)
                           "); wrap plain values with (bucket/grab x)")
                      {:index i :arg b})))))

(defn check-steps!
  "Throw unless every element of `steps` is a function. The message counts
   steps from 1; ex-data's :index counts from 0."
  [op steps]
  (doseq [[i f] (map-indexed vector steps)]
    (when-not (ifn? f)
      (throw (ex-info (str op ": step " (inc i) " is not a function (" (type/type-name f)
                           "); a step takes a value and returns a bucket")
                      {:index i :arg f})))))

(defn check-collect-opts!
  "Validate the options of `collect` (:logs, :meta, :errors) and :fail-fast?,
   which can't be combined with them."
  [op {:keys [logs meta errors] :as options}]
  (opts/check! op #{:logs :meta :errors :fail-fast?} options)
  (when (contains? options :logs) (strategy/check-logs! op logs))
  (when (contains? options :meta) (strategy/check-meta! op meta))
  (when (contains? options :errors) (strategy/check-errors! op errors))
  (check-booleans! op [:fail-fast?] options)
  (check-fail-fast! op options [:logs :meta :errors])
  options)

(defn- tagged-entries
  "The `k` entries (:logs or :errors) of `bucket`, each tagged with its id."
  [k bucket]
  (type/tag (get bucket k) (:id bucket)))

(defn collect
  "Combine buckets into one new Bucket whose :value is the vector of their
   values. Every input is looked at; log and error entries are tagged with the
   id of the input they came from and combined per the strategies in
   `options` (see bucket.core.strategy). The result has a fresh :id and no :name."
  [op buckets {:keys [logs meta errors]
               :or {logs :concat meta :merge errors :collect}
               :as options}]
  (check-collect-opts! op options)
  (let [bs (vec buckets)]
    (check-buckets! op bs)
    {:id (ulid/ulid)
     :meta (strategy/combine-meta meta (map :meta bs))
     :value (mapv :value bs)
     :logs (->> bs
                (map (partial tagged-entries :logs))
                (strategy/combine-logs logs))
     :errors (->> bs
                  (map (partial tagged-entries :errors))
                  (strategy/combine-errors errors))}))

;;; calling plain functions on buckets (lift, wrap)

(defn grab-args
  "Turn call arguments into Buckets per `mode`:
   - :auto   grab each argument that isn't a Bucket; Buckets pass through. A
             plain map with :id, :logs and :errors counts as a Bucket.
   - :never  leave them as they are (non-buckets are rejected later)
   - :always grab every argument, Buckets included (they become values)"
  [op mode args]
  (case mode
    :auto (mapv (fn [arg] (if (type/bucket? arg) arg (type/make op {:value arg}))) args)
    :never (vec args)
    :always (mapv (fn [arg] (type/make op {:value arg})) args)))

(defn combine-args
  "Combine argument buckets into one call bucket whose :value is the vector of
   their values. Like `collect`, but the result continues the first bucket: it
   keeps the first bucket's :id and :name. If any argument failed, the call
   bucket carries all their errors and a nil :value (the call won't happen).
   With no buckets, returns an empty call bucket."
  [op buckets options]
  (check-buckets! op buckets)
  (if (empty? buckets)
    (type/make op {:value []})
    (let [b0 (first buckets)
          g (collect op buckets options)]
      (-> g
          (assoc :id (:id b0))
          (cond->
            (contains? b0 :name) (assoc :name (:name b0))
            (type/failed? g) (assoc :value nil))
          type/untag-own))))

(defn- apply-to-values
  "Call plain `f` on the values of `call`. A Bucket it returns is absorbed
   (meta per `meta-strategy`); any other value becomes :value."
  [f call meta-strategy]
  (let [ret (apply f (:value call))]
    (if (type/bucket? ret)
      (absorb call ret meta-strategy)
      (assoc call :value ret))))

(defn invoke
  "Apply plain `f` to the values of call bucket `call` (from `combine-args`).

   f may return a plain value (it becomes :value) or a Bucket (absorbed like a
   step: its value, errors and logs are taken, meta combined). When :catch? is
   true (default), exceptions become :errors; it may also be a :throw-if
   predicate (see `attempt-fn`). Logs f makes continue at the depth `call`'s
   logs reached (bucket.log.entry/next-depth)."
  [f call {:keys [meta catch? op] :or {meta :merge catch? true op "bucketize"}}]
  (binding [log-entry/*depth* (log-entry/next-depth (:logs call))]
    (if (type/failed? call)
      (skip call op f true)
      (let [[ret failure] ((attempt-fn catch?) (fn [] (apply-to-values f call meta)))]
        (if failure
          (type/fail-caught call failure)
          ret)))))
