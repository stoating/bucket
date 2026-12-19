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
   :throw-if predicate (see bucket.core.type/attempt-fn). A non-bucket return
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
  "return for Buckets: bucket/grab, which documents the forms and options."
  {:malli/schema [:=> [:cat [:? :any] [:* [:cat :keyword :any]]] bs/Bucket]}
  ([]
   (pure nil))
  ([value & options]
   (->> (options-map value options)
        (merge {:value value})
        (type/make "grab"))))

(defn bind
  "bind (>>=) for Buckets, with skip logs and :meta, :on-failure: bucket/pass,
   which documents them."
  {:malli/schema [:=> [:cat bs/Bucket ifn?] bs/Bucket]}
  ([bucket f]
   (bind bucket f {}))
  ([bucket f {:keys [meta on-failure]
              :or {meta :merge on-failure :skip}
              :as options}]
   (step/check-options! "pass" #{:meta :on-failure} options)
   (m/bind (monad-with {:meta-strategy meta :on-failure on-failure :op "pass"})
           bucket f)))

(defn fmap
  "fmap for Buckets, its skip log naming f: bucket/stir-in."
  {:malli/schema [:=> [:cat bs/Bucket ifn?] bs/Bucket]}
  [bucket f]
  ;; the skip is handled here so its log names f, not fmap's inner step
  (if (type/failed? bucket)
    (step/skip bucket "stir-in" f true)
    (m/fmap (monad-with {:op "stir-in"}) f bucket)))

(defn join
  "join for Buckets; a value that isn't a bucket fails it: bucket/consolidate."
  {:malli/schema [:=> [:cat bs/Bucket] bs/Bucket]}
  ([bucket]
   (join bucket {}))
  ([bucket {:keys [meta] :or {meta :merge} :as options}]
   (step/check-options! "consolidate" #{:meta} options)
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
  "`lift`, its skip warnings and errors naming `op` (\"bucketize\", \"wrap\")."
  [op f {:keys [meta grab-args fail-fast? throw-if]
         :or {meta :merge grab-args :never}
         :as options}]
  (step/check-options! op #{:meta :grab-args :fail-fast? :throw-if} options)
  (step/check-fail-fast! op options [:meta])
  (fn [& args]
    (let [buckets (step/grab-args op grab-args args)]
      (if fail-fast?
        (lift-fail-fast op (or throw-if true) f buckets)
        (let [call (step/combine-args op buckets {:meta meta})]
          (step/invoke f call {:meta meta :op op :catch? (or throw-if true)}))))))

(defn lift
  "liftM for Buckets, continuing the first argument: bucket/bucketize, which
   documents the options."
  {:malli/schema [:=> [:cat ifn?] ifn?]}
  ([f]
   (lift f {}))
  ([f options]
   (lift-as "bucketize" f options)))

(defn- check-when!
  "recover's :when must be a function. A keyword is refused even though it can
   be called: `:when :reported` would look up :reported in each entry and never
   match."
  [op pred]
  (when-not (fn? pred)
    (throw (ex-info (str op ": :when must be a function of one error entry, such as "
                         "bucket.error/reported?, got " (type/type-name pred))
                    {:option :when}))))

(defn- covers-every-error?
  "True when `pred` (nil: any error) accepts every error of `bucket`."
  [pred bucket]
  (or (nil? pred)
      (every? pred (:errors bucket))))

(defn recover
  "catchError for Buckets, with :when and a log of what was recovered from:
   bucket/recover, which documents them."
  {:malli/schema [:=> [:cat bs/Bucket ifn?] bs/Bucket]}
  ([bucket f]
   (recover bucket f {}))
  ([bucket f {:keys [meta] :or {meta :merge} :as options}]
   (step/check-options! "recover" #{:meta :when} options {:when check-when!})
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

(def ^:private check-checks
  "check's own options: :explain must be a function, :message a string."
  {:explain (fn [_ explain]
              (when-not (ifn? explain)
                (throw (not-a-function-error ":explain" explain))))
   :message (fn [_ message]
              (when-not (string? message)
                (throw (ex-info (str "check: :message must be a string, got " (type/type-name message))
                                {:fn "check" :option :message}))))})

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
  "Fail the bucket when `valid?` rejects its value: bucket/check, which
   documents the options."
  {:malli/schema [:=> [:cat bs/Bucket ifn?] bs/Bucket]}
  ([bucket valid?]
   (check bucket valid? {}))
  ([bucket valid? options]
   (when-not (ifn? valid?)
     (throw (not-a-function-error "the predicate" valid?)))
   (step/check-options! "check" check-options options check-checks)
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
   ((>> f g h) x) = (bind (bind (f x) g) h). bucket/brigade."
  {:malli/schema [:=> [:cat ifn? [:* ifn?]] ifn?]}
  [f & more]
  (reduce (partial m/>=> (monad-with {:op "pass"}))
          (fn [x] (step/call-step "brigade" f x))
          more))

(defn sequence-m
  "sequence for Buckets, looking at every input (or, with :fail-fast?, the
   plain monad's): bucket/gather, which documents the options."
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
  "mapM for Buckets, each call protected like a bind step: bucket/gather-with."
  {:malli/schema [:=> [:cat ifn? sequential?] bs/Bucket]}
  ([f xs]
   (map-m f xs {}))
  ([f xs options]
   (step/check-collect-opts! "gather-with" options)
   (let [call (fn [x] (step/call-step "gather-with" f x))]
     (if (:fail-fast? options)
       (m/map-m (fail-fast-monad "gather-with") call xs)
       (step/collect "gather-with" (mapv call xs) options)))))
