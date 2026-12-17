(ns bucket.core.monad
  "Bucket as a monad: the `monad/Monad` instance, and the operations bucket.clj
   is built on, extended for Buckets.

   `instance` is the bare Bucket monad for the generic operations in `monad`:
   (monad/bind instance b f), (monad/fmap instance f b), ... It satisfies the
   monad laws exactly: it logs no skips and combines meta with :merge.

   The operations below take the same arguments as their `monad` counterparts
   minus the instance, and add what Buckets need:
   - pure        options (:logs, :errors, :meta, :name)
   - bind        :meta and :on-failure options, skip logging
   - fmap        skip logging named after f; exceptions become errors
   - join        a non-bucket value is a type error, not a crash; :meta
   - >>          one or more steps; the first is protected like a bind step
   bind, fmap, join and >> run on the generic operations with an instance
   configured from their options (see `monad-with`).

   These go beyond the generic versions, which stop at the first failure:
   - sequence-m, map-m  look at every input and collect all errors, tagging
                        entries with the bucket they came from
   - lift               the result continues the first argument bucket
   With :fail-fast? true they are the generic versions instead: they run on
   `fail-fast-monad` and stop at the first failure.

   The instance also implements `monad.error/MonadError` (throw-error is a
   failed bucket, catch-error is `recover`) and `monad.writer/MonadWriter`
   (tell is a bucket holding one log entry), so monad.instrument's
   `instrument` and `traced` work on buckets; bucket.wrap/wrap is built on
   `traced`.

   The Bucket type lives in bucket.core.type, the step machinery (absorbing a
   step's result, skipping, collecting) in bucket.core.step."
  (:require [bucket.core.step :as step]
            [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as log-entry]
            [monad :as m]
            [monad.error :as error]
            [monad.writer :as writer]
            [schemas.bucket :as bs]
            [util.format :as format]
            [util.opts :as opts]))

;;; the instance

(defn- caught-entry
  "What throw-error records for `error`: an exception as a caught entry,
   :thrown or :invalid (monad.instrument throws the exceptions it caught),
   anything else as is."
  [error]
  (if (instance? Throwable error)
    (error-entry/caught error)
    error))

(defn- handler-not-a-bucket [ret]
  (error-entry/misuse (str "recover: the handler must return a bucket (use grab), but it returned "
                           (type/type-name ret))))

(defn- replace-failure
  "`bucket` continued with the recovery handler's bucket `ret` in place of its
   `errors`. When `log-recovery?` and `ret` succeeded, an :info log names what
   was recovered from."
  [bucket ret errors meta-strategy log-recovery?]
  (-> bucket
      (assoc :errors [])
      (cond-> (and log-recovery? (not (type/failed? ret))) (step/log-recovered errors))
      (step/absorb ret meta-strategy)))

(defn- recover-with
  "catch-error for Buckets: `bucket` unchanged when it didn't fail, else
   continued with the bucket (handler errors) returns. A handler that throws
   or returns a non-bucket adds that error to the original ones."
  [bucket handler meta-strategy log-recovery?]
  (if-not (type/failed? bucket)
    bucket
    (let [errors (:errors bucket)
          [ret failure] (type/attempt (fn [] (handler errors)))]
      (cond
        failure (type/fail-caught bucket failure)
        (not (type/bucket? ret)) (type/fail bucket (handler-not-a-bucket ret))
        :else (replace-failure bucket ret errors meta-strategy log-recovery?)))))

(defn- call-step
  "Call bind's step `f` on `x`: protected (exceptions become errors) when
   `catch?` is true, else exceptions propagate; `catch?` may also be an
   :throw-if predicate (see bucket.core.step/attempt-fn). A non-bucket return
   is an error either way."
  [op catch? f x]
  (step/call-step op f x catch?))

(defn- log-entry-options
  "What tell was given, as options for bucket.log.entry/append: a message,
   or a map with :value (the message), :level, :depth and
   :check-secrets?."
  [entry]
  (if (map? entry) entry {:value entry}))

(defrecord BucketMonad [meta-strategy on-failure op log-skip? catch? log-recovery?]
  m/Monad
  (pure [_ v]
    (type/make op {:value v}))
  (bind [_ bucket f]
    (if (step/proceed? bucket on-failure)
      (let [result (call-step op catch? f (:value bucket))]
        (step/absorb bucket result meta-strategy))
      (step/skip bucket op f log-skip?)))

  error/MonadError
  (throw-error [_ error]
    (if (sequential? error)
      (apply type/failure (map caught-entry error))
      (type/failure (caught-entry error))))
  (catch-error [_ bucket handler]
    (recover-with bucket handler meta-strategy log-recovery?))

  writer/MonadWriter
  (tell [_ entry]
    (->> entry
         log-entry-options
         (log-entry/append (type/make op {})))))

(def ^:private bare-options
  "The configuration of the bare Bucket monad."
  {:meta-strategy :merge :on-failure :skip :op "bind" :log-skip? false :catch? true :log-recovery? false})

(def instance
  "The bare Bucket monad: skips failed buckets silently, merges meta, and
   recovers without logging it.
   - throw-error: a new failed bucket; the error is an exception (recorded
     with :kind :thrown, or :invalid when marked :bucket.error/invalid), a
     message, an error entry, or a vector of them
   - catch-error: the handler gets the errors vector (see `recover`)
   - tell: a new bucket holding nil and one log entry; the entry is a message
     or a map of bucket.log.entry/append options"
  (map->BucketMonad bare-options))

(defn monad-with
  "A Bucket monad configured with:
   - :meta-strategy  how bind combines meta (default :merge, see bucket.core.strategy)
   - :on-failure     :skip (default) | :continue | [:continue-if pred], see
                     bucket.core.step/proceed?
   - :op             the operation named in skip logs and error messages
   - :log-skip?      log skipped steps (default true; the bare `instance`
                     and wrap's internal one don't)
   - :catch?         bind catches exceptions thrown by a step (default true);
                     false lets them propagate
   - :log-recovery?  catch-error logs what it recovered from (default false)"
  [options]
  (map->BucketMonad (merge bare-options {:log-skip? true} options)))

(defn- fail-fast-monad
  "The plain Bucket monad that :fail-fast? true runs on: `instance`, naming
   `op` in error messages; exceptions handled per `catch?` (true, false or
   a :throw-if predicate)."
  ([op] (fail-fast-monad op true))
  ([op catch?]
   (monad-with {:op op :log-skip? false :catch? catch?})))

;;; extended operations

(def ^:private pure-options
  "The options pure takes after the value."
  #{:logs :errors :meta :name})

(defn- value-option-message
  "The error message for a :value option: the value is pure's first argument."
  [value]
  (str "grab: the value is the first argument, not a :value option. "
       "Write (grab x :meta ...), not (grab " (pr-str value) " :value x ...)"))

(def ^:private value-first-hint
  "Added to grab's unpaired-options error: the usual cause is a missing value."
  "The first argument is always the value: to grab nil with options, write (grab nil :errors [...])")

(defn- lone-map-message
  "The error message for a single map after grab's value, which could be
   meant as the options or as a mistake for (grab nil :meta {...})."
  [value]
  (str "grab: options after the value come in key/value pairs, got one map after "
       (if (keyword? value) (pr-str value) "the value")
       ". Write (grab x :meta {...}); to grab nil with options, write (grab nil :meta {...})"))

(defn- options-map
  "The keyword options after pure's `value` as a map; throws when they don't
   come in pairs (a lone map included) or include :value."
  [value options]
  (when (opts/lone-map? options)
    (throw (ex-info (lone-map-message value) {:fn "grab"})))
  (let [options-by-key (opts/keyword-args "grab" options value-first-hint)]
    (when (contains? options-by-key :value)
      (throw (ex-info (value-option-message value) {:fn "grab" :value value})))
    (opts/check! "grab" pure-options options-by-key)))

(defn pure
  "Wrap a value in a Bucket (return).

   Forms:
   - (pure)                          empty bucket, nil value
   - (pure value)
   - (pure value :opt v ...)         the value, then keyword options

   The first argument is always the value, so (pure :meta) holds :meta.
   Options: :logs, :errors, :meta, :name (see bucket.core.type/make).
   Unknown options, unpaired options and a :value option throw.

   Schema:
   ```clojure
   [:=> [:cat [:? :any] [:* [:cat :keyword :any]]] Bucket]
   ```"
  {:malli/schema [:=> [:cat [:? :any] [:* [:cat :keyword :any]]] bs/Bucket]}
  ([]
   (pure nil))
  ([value & options]
   (->> (options-map value options)
        (merge {:value value})
        (type/make "grab"))))

(defn bind
  "Chain Bucket computations (bind).

   A failed bucket is returned unchanged. Otherwise (f value) must return a
   Bucket, whose value and errors are taken and whose logs are appended; the
   result keeps `bucket`'s :id and :name. Exceptions thrown by f, or f
   returning a non-bucket, fail the result.

   Options:
   - :meta        combine the bucket's meta with the step's (default :merge);
                  see bucket.core.strategy
   - :on-failure  what to do when `bucket` already failed:
                  :skip (default) return it without calling f
                  :continue run f on the current value anyway; the existing
                    errors are kept and f's errors are added
                  [:continue-if pred] continue when (pred errors) is truthy,
                    else skip
   A skipped step is logged as a :warning (an entry of :kind :skip).

   Schema:
   ```clojure
   [:=> [:cat Bucket ifn?] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket ifn?] bs/Bucket]}
  ([bucket f]
   (bind bucket f {}))
  ([bucket f {:keys [meta on-failure]
              :or {meta :merge on-failure :skip}
              :as options}]
   (step/check-step-opts! "pass" #{:meta :on-failure} options)
   (m/bind (monad-with {:meta-strategy meta :on-failure on-failure :op "pass"})
           bucket f)))

(defn fmap
  "Apply a plain function to the value inside a Bucket (fmap).

   A failed bucket skips f (logged as a :warning). An exception
   thrown by f fails the bucket instead of escaping.

   Takes the bucket first, like `bind`, so it threads with ->.

   Schema:
   ```clojure
   [:=> [:cat Bucket ifn?] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket ifn?] bs/Bucket]}
  [bucket f]
  ;; the skip is handled here so its log names f, not fmap's inner step
  (if (type/failed? bucket)
    (step/skip bucket "stir-in" f true)
    (m/fmap (monad-with {:op "stir-in"}) f bucket)))

(defn join
  "Flatten a Bucket whose value is a Bucket (join).

   The inner bucket's value and errors are taken and its logs appended; the
   outer :id and :name are kept. A value that is not a Bucket is a type error
   and fails the result.

   Options:
   - :meta  combine outer and inner meta (default :merge)

   Schema:
   ```clojure
   [:=> [:cat Bucket] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket] bs/Bucket]}
  ([bucket]
   (join bucket {}))
  ([bucket {:keys [meta] :or {meta :merge} :as options}]
   (step/check-meta-opts! "consolidate" options)
   (cond
     (type/failed? bucket) bucket
     (type/bucket? (:value bucket)) (m/join (monad-with {:meta-strategy meta :op "consolidate"}) bucket)
     :else (type/fail bucket (error-entry/misuse
                              (str "consolidate: the value is " (type/type-name (:value bucket))
                                   ", not a bucket, so there is nothing to flatten. Consolidate a"
                                   " bucket whose value is a bucket, such as (grab (grab x))"))))))

(defn- lift-fail-fast
  "Call `f` on the values of `buckets` as the generic monad/lift does."
  [op catch? f buckets]
  (step/check-buckets! op buckets)
  (apply (m/lift (fail-fast-monad op catch?) f) buckets))

(defn lift-as
  "`lift`, for the operation named `op` (its skip warnings and error
   messages name it): bucket/bucketize is (lift-as \"bucketize\" ...),
   bucket.wrap/wrap lifts its traced step with (lift-as \"wrap\" ...)."
  [op f {:keys [meta grab-args fail-fast? throw-if]
         :or {meta :merge grab-args :never}
         :as options}]
  (step/check-step-opts! op #{:meta :grab-args :fail-fast? :throw-if} options)
  (when (contains? options :throw-if) (step/check-throw-if! op throw-if))
  (step/check-fail-fast! op options [:meta])
  (fn [& args]
    (let [buckets (step/grab-args op grab-args args)]
      (if fail-fast?
        (lift-fail-fast op (or throw-if true) f buckets)
        (let [call (step/combine-args op buckets {:meta meta})]
          (step/invoke f call {:meta meta :op op :catch? (or throw-if true)}))))))

(defn lift
  "Lift a plain function of any number of arguments to work on Buckets: the
   monad's liftM.

   ((lift f) b1 b2 ...) calls (f v1 v2 ...) and returns a Bucket that continues
   b1 (same :id and :name). Errors in any argument short-circuit, with a skip
   warning. f may also return a Bucket, which is absorbed. Exceptions thrown
   by f become :errors, as with every bucket operation.

   Options:
   - :meta        combine the arguments' meta and a returned bucket's (default :merge)
   - :grab-args   :never (default) arguments must be buckets | :auto grab
                  each argument that isn't a bucket | :always grab every one
   - :throw-if    a predicate on an exception f throws: truthy lets it
                  propagate, else it becomes the error (default: none,
                  every exception becomes the error, as with every bucket
                  operation). any? lets all through, as monad/lift does
   - :fail-fast?  false (default) | true: behave exactly like the generic
                  monad/lift: the result is a new bucket, carries only the
                  first failed argument's errors, and logs no skip; f's
                  result is the value as it is (a returned bucket isn't
                  absorbed). Can't be combined with :meta

   Schema:
   ```clojure
   [:=> [:cat ifn?] ifn?]
   ```"
  {:malli/schema [:=> [:cat ifn?] ifn?]}
  ([f]
   (lift f {}))
  ([f options]
   (lift-as "bucketize" f options)))

(defn- check-recover-opts!
  "Validate recover's options: :meta, and :when, which must be a function. A
   keyword is refused even though it can be called: `:when :reported` would
   look up :reported in each entry and never match."
  [options]
  (step/check-step-opts! "recover" #{:meta :when} options)
  (when (and (contains? options :when) (not (fn? (:when options))))
    (throw (ex-info (str "recover: :when must be a function of one error entry, such as "
                         "bucket.error/reported?, got " (type/type-name (:when options)))
                    {:option :when}))))

(defn- covers-every-error?
  "True when `pred` (nil: any error) accepts every error of `bucket`."
  [pred bucket]
  (or (nil? pred)
      (every? pred (:errors bucket))))

(defn recover
  "Handle a failed Bucket (MonadError's catchError).

   If `bucket` has no errors it is returned unchanged and f is not called.
   Otherwise (f errors) is called with the errors vector and must return a
   Bucket, which replaces the failure: its value and errors are taken (so a
   successful bucket clears the errors, a failed one replaces them) and its
   logs appended. The result keeps `bucket`'s :id and :name, and an :info log
   entry records which errors were recovered from.

   With :when, f is only called when the predicate accepts every error;
   otherwise the bucket is returned unchanged, still failed. So
   `:when bucket.error/reported?` recovers from the failures your code
   reported but leaves exceptions and misuse errors alone.

   If f or the :when predicate throws, or f returns a non-bucket, the
   original errors are kept and the new error is added.

   Options:
   - :meta  combine the bucket's meta with the returned bucket's (default :merge)
   - :when  a predicate on one error entry (default: every error is recovered
            from); see bucket.error/reported?, thrown? and misuse?

   Schema:
   ```clojure
   [:=> [:cat Bucket ifn?] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket ifn?] bs/Bucket]}
  ([bucket f]
   (recover bucket f {}))
  ([bucket f {:keys [meta] :or {meta :merge} :as options}]
   (check-recover-opts! options)
   (let [[covered? failure] (type/attempt (fn [] (covers-every-error? (:when options) bucket)))]
     (cond
       failure (type/fail-caught bucket failure)
       covered? (error/catch-error (monad-with {:meta-strategy meta :op "recover" :log-recovery? true})
                                   bucket f)
       :else bucket))))

(def ^:private check-options
  "The options check takes."
  #{:explain :message})

(defn- not-a-function-error
  "The ex-info thrown when check's `what` (\"the predicate\", \":explain\")
   can't be called."
  [what x]
  (ex-info (str "check: " what " must be a function of the value, got " (type/type-name x))
           {:fn "check"}))

(defn- check-check-opts!
  "Validate check's predicate `valid?` and its options: :explain must be a
   function, :message a string."
  [valid? {:keys [explain message] :as options}]
  (step/check-step-opts! "check" check-options options)
  (when-not (ifn? valid?)
    (throw (not-a-function-error "the predicate" valid?)))
  (when (and (contains? options :explain) (not (ifn? explain)))
    (throw (not-a-function-error ":explain" explain)))
  (when (and (contains? options :message) (not (string? message)))
    (throw (ex-info (str "check: :message must be a string, got " (type/type-name message))
                    {:fn "check" :option :message}))))

(defn- rejection
  "The :invalid entry for `value`, which `valid?` rejected: the :message
   option, or a message naming valid?; the :explain option's result as its
   :data."
  [valid? value {:keys [explain message]}]
  (error-entry/invalid (or message (str "check failed: " (format/fn-name valid?)))
                       (when explain (explain value))))

(defn- check-value
  "nil when `valid?` accepts `value`, else the :invalid entry rejecting it."
  [valid? value options]
  (when-not (valid? value)
    (rejection valid? value options)))

(defn check
  "Check the value of `bucket` with the predicate `valid?`.

   When (valid? value) is truthy the bucket is returned unchanged. Otherwise
   it fails with one error entry of :kind :invalid (value nil); its :message
   is the :message option or \"check failed: <valid?'s name>\", its :data
   what (explain value) returns. A failed bucket skips the check. If valid?
   or explain throws, the bucket fails with that exception instead.

   Options:
   - :explain    a function of the value saying why it is invalid, kept as
                 the entry's :data (default: none)
   - :message    the entry's :message (default names valid?)
   A skipped check is logged as a :warning (an entry of :kind :skip).

   Schema:
   ```clojure
   [:=> [:cat Bucket ifn?] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket ifn?] bs/Bucket]}
  ([bucket valid?]
   (check bucket valid? {}))
  ([bucket valid? options]
   (check-check-opts! valid? options)
   (step/check-buckets! "check" [bucket])
   (if (type/failed? bucket)
     (step/skip bucket "check" valid? true)
     (let [[invalid failure] (type/attempt (fn [] (check-value valid? (:value bucket) options)))]
       (cond
         failure (type/fail-caught bucket failure)
         invalid (type/fail bucket invalid)
         :else bucket)))))

(defn >>
  "Left-to-right Kleisli composition of one or more steps:
   ((>> f g h) x) = (bind (bind (f x) g) h).

   The first step is called like a bind step (an exception or a non-bucket
   return fails the bucket); the rest run through bind, so a failure skips
   them.

   Schema:
   ```clojure
   [:=> [:cat ifn? [:* ifn?]] ifn?]
   ```"
  {:malli/schema [:=> [:cat ifn? [:* ifn?]] ifn?]}
  [f & more]
  (reduce (partial m/>=> (monad-with {:op "pass"}))
          (fn [x] (step/call-step "brigade" f x))
          more))

(defn sequence-m
  "Collect buckets into one new Bucket whose :value is the vector of values.

   Every bucket is looked at: by default all errors are collected, so the
   result fails if any input failed. Log and error entries are tagged with
   :bucket, the id of the input they came from. The result is a new bucket
   (fresh :id, no :name).

   Options (see bucket.core.strategy):
   - :logs        :concat (default) | :chronological | :take-first | :take-last | :drop | [:keep-if pred] | fn
   - :meta        :merge (default) | :take-first | :take-last | [:take-if pred] | fn
   - :errors      :collect (default) | :take-first | fn
   - :fail-fast?  false (default) | true: behave exactly like the generic
                  monad/sequence-m: stop at the first failed bucket, whose
                  errors the result carries, with the logs up to it and a nil
                  value. Can't be combined with :logs, :meta or :errors

   Schema:
   ```clojure
   [:=> [:cat [:sequential Bucket]] Bucket]
   ```"
  {:malli/schema [:=> [:cat [:sequential bs/Bucket]] bs/Bucket]}
  ([buckets]
   (sequence-m buckets {}))
  ([buckets options]
   (step/check-collect-opts! "gather" options)
   (if (:fail-fast? options)
     (do (step/check-buckets! "gather" (vec buckets))
         (m/sequence-m (fail-fast-monad "gather") buckets))
     (step/collect "gather" buckets options))))

(defn map-m
  "Call f (value -> Bucket) on each item and gather the results.

   Each call is protected like a `bind` step: exceptions and non-bucket returns
   become errors of that item. Takes the same options as `sequence-m`. With
   :fail-fast? true it behaves exactly like the generic monad/map-m: f isn't
   called on the items after the first failure.

   Schema:
   ```clojure
   [:=> [:cat ifn? sequential?] Bucket]
   ```"
  {:malli/schema [:=> [:cat ifn? sequential?] bs/Bucket]}
  ([f xs]
   (map-m f xs {}))
  ([f xs options]
   (step/check-collect-opts! "gather-with" options)
   (let [call (fn [x] (step/call-step "gather-with" f x))]
     (if (:fail-fast? options)
       (m/map-m (fail-fast-monad "gather-with") call xs)
       (step/collect "gather-with" (mapv call xs) options)))))
