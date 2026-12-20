(ns bucket.monad.run
  "One step on one bucket: what bind does with a step's result. Calling a
   step (its exceptions and non-bucket returns become a failed bucket),
   continuing the bucket with what the step returned, or skipping it when
   the bucket already failed. Also what join and tell make. Used by
   bucket.monad; many buckets at once are in bucket.monad.combine."
  (:require [bucket.types :refer [AnyFn Bucket ContinueIf MetaFn ThrowIf]]
            [bucket.opts :as opts]
            [bucket.util.format :as format]
            [bucket.core.strategy :as strategy]
            [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as log-entry]))

(defn require-bucket
  "`ret` when it is a Bucket, else a failure saying step `f` of `op` must return one."
  {:malli/schema [:=> [:cat :string AnyFn :any] Bucket]}
  [op f ret]
  (if (type/bucket? ret)
    ret
    (type/failure (error-entry/misuse (str op ": " (format/fn-name f) " returned " (opts/type-name ret)
                                           ", not a bucket. A step must return a bucket: make a plain"
                                           " function a step with b/step or b/wrap")))))

(defn call-step
  "(f x) for a step: exceptions (as `throw-if` lets through, see
   bucket.core.type/attempt-fn) and non-bucket returns become a failed bucket."
  {:malli/schema [:function
                 [:=> [:cat :string AnyFn :any] Bucket]
                 [:=> [:cat :string AnyFn :any [:maybe [:or :boolean ThrowIf]]] Bucket]]}
  ([op f x] (call-step op f x nil))
  ([op f x throw-if]
   (let [[ret failure] ((type/attempt-fn throw-if) (fn [] (f x)))]
     (if failure
       (type/caught-failure failure)
       (require-bucket op f ret)))))

(defn continue-with
  "`outer` continued with its step's result `inner`: inner's value, both
   errors and logs, metas combined by `meta-fn`; outer's :id and :name."
  {:malli/schema [:=> [:cat Bucket Bucket MetaFn] Bucket]}
  [outer inner meta-fn]
  (-> outer
      (assoc :value (:value inner)
             :errors (-> outer
                         :errors
                         vec
                         (into (:errors inner)))
             :meta (strategy/combine meta-fn {} [(:meta outer) (:meta inner)]))
      (update :logs into (:logs inner))
      type/untag-own))

(defn nothing-to-flatten
  "`bucket` failed because its value isn't a bucket, so join has nothing to flatten."
  {:malli/schema [:=> [:cat Bucket] Bucket]}
  [bucket]
  (type/fail bucket (error-entry/misuse
                     (str "consolidate: the value is " (opts/type-name (:value bucket))
                          ", not a bucket, so there is nothing to flatten. Consolidate a"
                          " bucket whose value is a bucket, such as (grab (grab x))"))))

(defn told
  "The bucket tell makes in `op`: nil, with one log entry, `entry` (a message or a map of
   bucket.log.entry/append options)."
  {:malli/schema [:=> [:cat :string :any] Bucket]}
  [op entry]
  (->> (if (map? entry) entry {:value entry})
       (log-entry/append (type/make op {}))))

(defn proceed?
  "Should a step run on `bucket`: it hasn't failed, or `continue-if` accepts every one of its errors?"
  {:malli/schema [:=> [:cat Bucket ContinueIf] :boolean]}
  [bucket continue-if]
  (or (not (type/failed? bucket))
      (every? (fn [error] (boolean (continue-if error))) (:errors bucket))))

(defn count-errors
  "\"1 error\", \"2 errors\"."
  {:malli/schema [:=> [:cat nat-int?] :string]}
  [n]
  (str n " error" (when (not= 1 n) "s")))

(defn- step-name
  "The name of step `f`: a function named per bucket.util.format/fn-name, or a name."
  {:malli/schema [:=> [:cat [:or :string AnyFn]] :string]}
  [f]
  (if (string? f) f (format/fn-name f)))

(defn skip-message
  "Text of the :warning logged when `op` skips step `f` because `bucket` failed."
  {:malli/schema [:=> [:cat Bucket :string [:or :string AnyFn]] :string]}
  [bucket op f]
  (str "skipped " op " " (step-name f)
       ": the bucket has " (-> bucket
                               :errors
                               count
                               count-errors)))

(defn skip
  "Failed `bucket` with step `f` skipped, logging a :warning when
   `warn-on-skip?`. The bare monad doesn't, so the monad laws hold."
  {:malli/schema [:=> [:cat Bucket :string [:or :string AnyFn] :boolean] Bucket]}
  [bucket op f warn-on-skip?]
  (if warn-on-skip?
    (log-entry/append bucket {:level :warning
                              :kind :skip
                              :fn (step-name f)
                              :value (skip-message bucket op f)})
    bucket))
