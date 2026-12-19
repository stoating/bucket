(ns bucket.core.step
  "Running steps on Buckets: the machinery bucket.core.monad and bucket.wrap
   are built on. Failing steps never throw (errors become entries); mistakes
   found up front (bad options, non-bucket arguments) throw."
  (:require [bucket.util.format :as format]
            [bucket.opts :as opts]
            [bucket.core.strategy :as strategy]
            [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as log-entry]
            [bucket.record.standard :as record]
            [clj-ulid :as ulid]
            [clojure.string]))

;;; one bucket continuing with the result of a step

(defn continue-with
  "`outer` continued with its step's result `inner`: inner's value, both
   errors and logs, meta per `meta-strategy`; outer's :id and :name."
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
  "`ret` when it is a Bucket, else a failure saying step `f` of `op` must return one."
  [op f ret]
  (if (type/bucket? ret)
    ret
    (type/failure (error-entry/misuse (str op ": " (format/fn-name f) " returned " (type/type-name ret)
                                           ", not a bucket. A step must return a bucket: make a plain"
                                           " function a step with b/step or b/wrap")))))

(defn call-step
  "(f x) for a step: exceptions (as `throw-if` lets through, see
   bucket.core.type/attempt-fn) and non-bucket returns become a failed bucket."
  ([op f x] (call-step op f x nil))
  ([op f x throw-if]
   (let [[ret failure] ((type/attempt-fn throw-if) (fn [] (f x)))]
     (if failure
       (type/caught-failure failure)
       (require-bucket op f ret)))))

(defn- continue-if? [s]
  (and (vector? s) (= :continue-if (first s)) (= 2 (count s)) (ifn? (second s))))

(defn check-on-failure!
  "Throw unless `s` is :skip, :continue or [:continue-if pred]."
  [op s]
  (opts/check-choice! op :on-failure [:skip :continue] s continue-if? "[:continue-if pred]"))

(defn check-throw-if!
  "Throw unless :throw-if is a function or a var. A keyword is refused:
   (:fatal? e) on an exception is always nil."
  [op pred]
  (when-not (or (fn? pred) (var? pred))
    (throw (ex-info (str op ": :throw-if must be a function of the exception, such as any? to "
                         "let every exception through, got " (type/type-name pred))
                    {:option :throw-if :value pred})))
  pred)

(defn check-booleans!
  "Throw unless each of the options `ks` that is given is true or false."
  [op ks options]
  (doseq [k ks
          :when (and (contains? options k) (not (boolean? (get options k))))]
    (throw (ex-info (str op ": " k " must be true or false, got " (pr-str (get options k)))
                    {:option k :value (get options k)}))))

(defn check-fn-name!
  "Validate a :fn-name option: a non-blank string."
  [op v]
  (when-not (and (string? v) (not (clojure.string/blank? v)))
    (throw (ex-info (str op ": :fn-name must be a non-blank string, got " (pr-str v))
                    {:option :fn-name :value v})))
  v)

(defn- check-boolean! [k]
  (fn [op v] (check-booleans! op [k] {k v})))

(defn- check-choice! [k choices]
  (fn [op v] (opts/check-choice! op k choices v)))

(def ^:private option-checks
  "How each option shared by several operations is checked: (check op value)."
  {:meta strategy/check-meta!
   :logs strategy/check-logs!
   :errors strategy/check-errors!
   :on-failure check-on-failure!
   :grab-args (check-choice! :grab-args [:auto :never :always])
   :unmark-args (check-choice! :unmark-args [:auto :never])
   :fail-fast? (check-boolean! :fail-fast?)
   :capture-stdout? (check-boolean! :capture-stdout?)
   :throw-if check-throw-if!
   :fn-name check-fn-name!
   :record-fn record/check-record-fn!})

(defn check-options!
  "Throw unless `options` has only `allowed` keys, each valid; `own` checks go over the shared ones."
  ([op allowed options]
   (check-options! op allowed options {}))
  ([op allowed options own]
   (opts/check! op allowed options)
   (doseq [[k v] (sort-by key options)
           :let [check (get own k (get option-checks k))]
           :when check]
     (check op v))
   options))

(defn- fail-fast-conflict-message
  "Why :fail-fast? can't be combined with the options `conflicting`."
  [op conflicting]
  (str op ": :fail-fast? true stops at the first failure like the plain monad, "
       "so it can't be combined with " (clojure.string/join ", " conflicting)))

(defn check-fail-fast!
  "Throw when :fail-fast? true comes with any of `vanilla-excludes`, which the plain monad ignores."
  [op options vanilla-excludes]
  (let [conflicting (->> vanilla-excludes
                         (filter (partial contains? options))
                         sort)]
    (when (and (true? (:fail-fast? options)) (seq conflicting))
      (throw (ex-info (fail-fast-conflict-message op conflicting)
                      {:fn op :options (vec conflicting)})))))

;;; failure handling

(defn proceed?
  "Should a step run on `bucket` per :on-failure (:skip, :continue, [:continue-if pred])?"
  [bucket on-failure]
  (or (not (type/failed? bucket))
      (= :continue on-failure)
      (and (continue-if? on-failure) (boolean ((second on-failure) (:errors bucket))))))

(defn- count-errors [n]
  (str n " error" (when (not= 1 n) "s")))

(defn- step-name
  "The name of step `f`: a function named per bucket.util.format/fn-name, or a name."
  [f]
  (if (string? f) f (format/fn-name f)))

(defn skip-message
  "Text of the :warning logged when `op` skips step `f` because `bucket` failed."
  [bucket op f]
  (str "skipped " op " " (step-name f)
       ": the bucket has " (-> bucket
                               :errors
                               count
                               count-errors)))

(defn skip
  "Failed `bucket` with step `f` skipped, logging a :warning when
   `warn-on-skip?`. The bare monad doesn't, so the monad laws hold."
  [bucket op f warn-on-skip?]
  (if warn-on-skip?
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
  "Throw unless every element of `buckets` is a Bucket (the message counts from 1)."
  [op buckets]
  (doseq [[i b] (map-indexed vector buckets)]
    (when-not (type/bucket? b)
      (throw (ex-info (str op ": argument " (inc i) " is not a bucket (" (type/type-name b)
                           "); wrap plain values with (bucket/grab x)")
                      {:index i :arg b})))))

(defn check-steps!
  "Throw unless every element of `steps` is a function (the message counts from 1)."
  [op steps]
  (doseq [[i f] (map-indexed vector steps)]
    (when-not (ifn? f)
      (throw (ex-info (str op ": step " (inc i) " is not a function (" (type/type-name f)
                           "); a step takes a value and returns a bucket")
                      {:index i :arg f})))))

(defn check-combine-opts!
  "Throw unless `combine`'s options are valid; :fail-fast? excludes the strategies."
  [op options]
  (check-options! op #{:logs :meta :errors :fail-fast?} options)
  (check-fail-fast! op options [:logs :meta :errors])
  options)

(defn- tagged-entries
  "The `k` entries (:logs or :errors) of `bucket`, each tagged with its id."
  [k bucket]
  (type/tag (get bucket k) (:id bucket)))

(defn combine
  "A new Bucket holding the values of `buckets`, their entries tagged with
   their bucket's id and combined per the strategies in `options`."
  [op buckets {:keys [logs meta errors]
               :or {logs :concat meta :merge errors :collect}
               :as options}]
  (check-combine-opts! op options)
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
  "Call arguments as Buckets per `mode`: :auto (grab non-buckets), :never, :always."
  [op mode args]
  (case mode
    :auto (mapv (fn [arg] (if (type/bucket? arg) arg (type/make op {:value arg}))) args)
    :never (vec args)
    :always (mapv (fn [arg] (type/make op {:value arg})) args)))

(defn combine-args
  "`combine`, continuing the first bucket (its :id and :name); a nil
   :value when any argument failed, since the call won't happen."
  [op buckets options]
  (check-buckets! op buckets)
  (if (empty? buckets)
    (type/make op {:value []})
    (let [b0 (first buckets)
          g (combine op buckets options)]
      (-> g
          (assoc :id (:id b0))
          (cond->
            (contains? b0 :name) (assoc :name (:name b0))
            (type/failed? g) (assoc :value nil))
          type/untag-own))))

(defn- apply-to-values
  "Call plain `f` on `call`'s values: a Bucket it returns is continued with, else its value is."
  [f call meta-strategy]
  (let [ret (apply f (:value call))]
    (if (type/bucket? ret)
      (continue-with call ret meta-strategy)
      (assoc call :value ret))))

(defn invoke
  "Apply plain `f` to the values of call bucket `call` (from `combine-args`);
   exceptions become errors per :catch? (see bucket.core.type/attempt-fn)."
  [f call {:keys [meta catch? op] :or {meta :merge catch? true op "bucketize"}}]
  (binding [log-entry/*depth* (log-entry/next-depth (:logs call))]
    (if (type/failed? call)
      (skip call op f true)
      (let [[ret failure] ((type/attempt-fn catch?) (fn [] (apply-to-values f call meta)))]
        (if failure
          (type/fail-caught call failure)
          ret)))))
