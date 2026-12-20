(ns bucket.monad
  "Bucket as a monad: the `monad/Monad` instance, and the operations bucket.clj
   is built on, extended for Buckets. Read `monad` (the plain monad) first;
   this is the next step down.

   `instance` is the bare Bucket monad for the generic operations in `monad`:
   (monad/bind instance b f), (monad/fmap instance f b), ... It satisfies the
   monad laws exactly: it logs no skips and combines meta with :merge.

   The operations below take the same arguments as their `monad` counterparts
   minus the instance, and add what Buckets need:
   - pure        options (:logs, :errors, :meta, :name)
   - bind        :meta-fn and :continue-if options, skip logging
   - fmap        skip logging named after f; exceptions become errors
   - join        a non-bucket value is a type error, not a crash; :meta-fn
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

   Reading on, top to bottom: each file is one level down.
   - bucket.monad.run       one step on one bucket: call it, continue with
                            its result, or skip it (bind, join, tell)
   - bucket.monad.combine   many buckets into one (sequence-m, map-m, lift)
   - bucket.monad.recover   throw-error and catch-error (recover)
   - bucket.monad.check     check's options and its :invalid entry
   - bucket.monad.grab      pure's options and their messages
   - bucket.core.options    the option checks every operation shares
   - bucket.core.strategy   combining :meta, :logs and :errors
   - bucket.core.type       the Bucket map itself"
  (:require [bucket.types :refer [AnyFn Bucket BucketFn BucketizeOptions CheckOptions ConsolidateOptions ContinueIf ErrorHandler GatherOptions GrabOptions MetaFn MonadInstance PassOptions Predicate PureFn RecoverOptions Step ThrowIf keyword-options]]
            [bucket.opts :as opts]
            [bucket.core.options :as options]
            [bucket.core.type :as type]
            [bucket.monad.check :as check]
            [bucket.monad.combine :as combine]
            [bucket.monad.grab :as grab]
            [bucket.monad.recover :as recover]
            [bucket.monad.run :as run]
            [monad :as m]
            [monad.error :as error]
            [monad.writer :as writer]))

(defrecord BucketMonad [meta-fn continue-if op warn-on-skip? catch? log-recovery?]
  m/Monad
  (pure [_ v]
    (type/make op {:value v}))
  (bind [_ bucket f]
    (if (run/proceed? bucket continue-if)
      (let [result (run/call-step op f (:value bucket) catch?)]
        (run/continue-with bucket result meta-fn))
      (run/skip bucket op f warn-on-skip?)))

  error/MonadError
  (throw-error [_ error]
    (recover/thrown error))
  (catch-error [_ bucket handler]
    (recover/recover-with bucket handler meta-fn log-recovery?))

  writer/MonadWriter
  (tell [_ entry]
    (run/told op entry)))

(def ^:private defaults
  {:meta-fn merge :continue-if (constantly false) :op "bind" :warn-on-skip? false :catch? true :log-recovery? false})

(defn monad-with
  "A Bucket monad configured with:
   - :meta-fn        how bind combines meta (default merge, see bucket.core.strategy)
   - :continue-if    run bind's step on a failed bucket when this accepts
                     every error entry (default (constantly false): skip it),
                     see bucket.monad.run/proceed?
   - :op             the operation named in skip logs and error messages
   - :warn-on-skip?  log a :warning for each step skipped because the bucket
                     failed (default false)
   - :catch?         bind catches exceptions thrown by a step (default true);
                     false lets them propagate, a predicate is a :throw-if
   - :log-recovery?  catch-error logs what it recovered from (default false)"
  {:malli/schema [:=> [:cat [:map
                             [:meta-fn {:optional true} MetaFn]
                             [:continue-if {:optional true} ContinueIf]
                             [:op {:optional true} :string]
                             [:warn-on-skip? {:optional true} :boolean]
                             [:catch? {:optional true} [:maybe [:or :boolean ThrowIf]]]
                             [:log-recovery? {:optional true} :boolean]]]
                  MonadInstance]}
  [options]
  (map->BucketMonad (merge defaults options)))

(def instance
  "The bare Bucket monad: skips failed buckets silently, merges meta, and
   recovers without logging it.
   - throw-error: a new failed bucket; the error is an exception (recorded
     with :kind :thrown, or :invalid when marked :bucket.error/invalid), a
     message, an error entry, or a vector of them
   - catch-error: the handler gets the errors vector (see `recover`)
   - tell: a new bucket holding nil and one log entry; the entry is a message
     or a map of bucket.log.entry/append options"
  (monad-with {}))

(defn- fail-fast-monad
  "The plain Bucket monad that :fail-fast? true runs on, naming `op` in errors."
  {:malli/schema [:function
                 [:=> [:cat :string] MonadInstance]
                 [:=> [:cat :string [:or :boolean ThrowIf]] MonadInstance]]}
  ([op] (fail-fast-monad op true))
  ([op catch?]
   (monad-with {:op op :catch? catch?})))

(defn pure
  "return for Buckets: bucket/grab, which documents the forms and options."
  {:malli/schema [:function
                 [:=> [:cat] Bucket]
                 [:=> [:cat :any (keyword-options GrabOptions)] Bucket]]}
  ([]
   (pure nil))
  ([value & options]
   (->> (grab/options-map value options)
        (merge {:value value})
        (type/make "grab"))))

(defn bind
  "bucket/pass: bind (>>=) for Buckets, with skip logs, :meta-fn and :continue-if."
  {:malli/schema [:function
                 [:=> [:cat Bucket Step] Bucket]
                 [:=> [:cat Bucket Step PassOptions] Bucket]]}
  ([bucket f]
   (bind bucket f {}))
  ([bucket f {:keys [meta-fn continue-if]
              :or {meta-fn merge continue-if (constantly false)}
              :as options}]
   (options/check-options! "pass" #{:meta-fn :continue-if} options)
   (m/bind (monad-with {:meta-fn meta-fn :continue-if continue-if :op "pass" :warn-on-skip? true})
           bucket f)))

(defn fmap
  "fmap for Buckets, its skip log naming f: bucket/stir-in."
  {:malli/schema [:=> [:cat Bucket PureFn] Bucket]}
  [bucket f]
  ;; the skip is handled here so its log names f, not fmap's inner step
  (if (type/failed? bucket)
    (run/skip bucket "stir-in" f true)
    (m/fmap (monad-with {:op "stir-in" :warn-on-skip? true}) f bucket)))

(defn join
  "join for Buckets; a value that isn't a bucket fails it: bucket/consolidate."
  {:malli/schema [:function
                 [:=> [:cat Bucket] Bucket]
                 [:=> [:cat Bucket ConsolidateOptions] Bucket]]}
  ([bucket]
   (join bucket {}))
  ([bucket {:keys [meta-fn] :or {meta-fn merge} :as options}]
   (options/check-options! "consolidate" #{:meta-fn} options)
   (cond
     (type/failed? bucket) bucket
     (type/bucket? (:value bucket)) (m/join (monad-with {:meta-fn meta-fn :op "consolidate" :warn-on-skip? true}) bucket)
     :else (run/nothing-to-flatten bucket))))

(defn >>
  "bucket/brigade: ((>> f g h) x) = (bind (bind (f x) g) h)."
  {:malli/schema [:=> [:cat Step [:* Step]] Step]}
  [f & more]
  (reduce (partial m/>=> (monad-with {:op "pass" :warn-on-skip? true}))
          (fn [x] (run/call-step "brigade" f x))
          more))

(defn recover
  "bucket/recover: catchError for Buckets, with :recover-if and a log of the recovery."
  {:malli/schema [:function
                 [:=> [:cat Bucket ErrorHandler] Bucket]
                 [:=> [:cat Bucket ErrorHandler RecoverOptions] Bucket]]}
  ([bucket f]
   (recover bucket f {}))
  ([bucket f {:keys [meta-fn recover-if] :or {meta-fn merge recover-if (constantly true)} :as options}]
   (options/check-options! "recover" #{:meta-fn :recover-if} options)
   (let [[covered? failure] (type/attempt (fn [] (recover/covers-every-error? recover-if bucket)))]
     (cond
       failure (type/fail-caught bucket failure)
       covered? (error/catch-error (monad-with {:meta-fn meta-fn :op "recover" :log-recovery? true})
                                   bucket f)
       :else bucket))))

(defn check
  "bucket/check: fail the bucket when `valid?` rejects its value."
  {:malli/schema [:function
                 [:=> [:cat Bucket Predicate] Bucket]
                 [:=> [:cat Bucket Predicate CheckOptions] Bucket]]}
  ([bucket valid?]
   (check bucket valid? {}))
  ([bucket valid? options]
   (when-not (keyword? valid?)
     (opts/check-fn! "check" "the predicate" "the value" valid?))
   (options/check-options! "check" check/options options check/option-checks)
   (options/check-buckets! "check" [bucket])
   (if (type/failed? bucket)
     (run/skip bucket "check" valid? true)
     (let [[invalid failure] (type/attempt (fn [] (check/check-value valid? (:value bucket) options)))]
       (cond
         failure (type/fail-caught bucket failure)
         invalid (type/fail bucket invalid)
         :else bucket)))))

(defn sequence-m
  "bucket/gather: sequence for Buckets, looking at every input unless :fail-fast?."
  {:malli/schema [:function
                 [:=> [:cat [:sequential Bucket]] Bucket]
                 [:=> [:cat [:sequential Bucket] GatherOptions] Bucket]]}
  ([buckets]
   (sequence-m buckets {}))
  ([buckets options]
   (options/check-combine-opts! "gather" options)
   (if (:fail-fast? options)
     (do (options/check-buckets! "gather" (vec buckets))
         (m/sequence-m (fail-fast-monad "gather") buckets))
     (combine/combine "gather" buckets options))))

(defn map-m
  "mapM for Buckets, each call protected like a bind step: bucket/gather-with."
  {:malli/schema [:function
                 [:=> [:cat Step seqable?] Bucket]
                 [:=> [:cat Step seqable? GatherOptions] Bucket]]}
  ([f xs]
   (map-m f xs {}))
  ([f xs options]
   (options/check-combine-opts! "gather-with" options)
   (let [call (fn [x] (run/call-step "gather-with" f x))]
     (if (:fail-fast? options)
       (m/map-m (fail-fast-monad "gather-with") call xs)
       (combine/combine "gather-with" (mapv call xs) options)))))

(defn- lift-fail-fast
  "Call `f` on the values of `buckets` as the generic monad/lift does."
  {:malli/schema [:=> [:cat :string [:or :boolean ThrowIf] AnyFn [:sequential :any]] Bucket]}
  [op catch? f buckets]
  (options/check-buckets! op buckets "or pass a :grab-if that accepts them")
  (apply (m/lift (fail-fast-monad op catch?) f) buckets))

(defn lift-as
  "`lift`, its skip warnings and errors naming `op` (\"bucketize\", \"wrap\")."
  {:malli/schema [:=> [:cat :string AnyFn BucketizeOptions] BucketFn]}
  [op f {:keys [meta-fn grab-if fail-fast? throw-if]
         :or {meta-fn merge grab-if (constantly false)}
         :as options}]
  (options/check-options! op #{:meta-fn :grab-if :fail-fast? :throw-if} options)
  (options/check-fail-fast! op options [:meta-fn])
  (fn [& args]
    (let [buckets (combine/grab-args op grab-if args)]
      (if fail-fast?
        (lift-fail-fast op (or throw-if true) f buckets)
        (let [call (combine/combine-args op buckets {:meta-fn meta-fn})]
          (combine/invoke f call {:meta-fn meta-fn :op op :catch? (or throw-if true)}))))))

(defn lift
  "bucket/bucketize: liftM for Buckets, continuing the first argument."
  {:malli/schema [:function
                 [:=> [:cat AnyFn] BucketFn]
                 [:=> [:cat AnyFn BucketizeOptions] BucketFn]]}
  ([f]
   (lift f {}))
  ([f options]
   (lift-as "bucketize" f options)))
