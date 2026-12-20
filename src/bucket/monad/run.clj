(ns bucket.monad.run
  "One step on one bucket: what bind does with a step's result. Calling a
   step (its exceptions and non-bucket returns become a failed bucket),
   continuing the bucket with what the step returned, or skipping it when
   the bucket already failed. Also what join and tell make. Used by
   bucket.monad; many buckets at once are in bucket.monad.combine."
  (:require [bucket.util.format :as format]
            [bucket.core.options :as options]
            [bucket.core.strategy :as strategy]
            [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as log-entry]))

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

(defn nothing-to-flatten
  "`bucket` failed because its value isn't a bucket, so join has nothing to flatten."
  [bucket]
  (type/fail bucket (error-entry/misuse
                     (str "consolidate: the value is " (type/type-name (:value bucket))
                          ", not a bucket, so there is nothing to flatten. Consolidate a"
                          " bucket whose value is a bucket, such as (grab (grab x))"))))

(defn told
  "The bucket tell makes in `op`: nil, with one log entry, `entry` (a message or a map of
   bucket.log.entry/append options)."
  [op entry]
  (->> (if (map? entry) entry {:value entry})
       (log-entry/append (type/make op {}))))

(defn proceed?
  "Should a step run on `bucket` per :on-failure (:skip, :continue, [:continue-if pred])?"
  [bucket on-failure]
  (or (not (type/failed? bucket))
      (= :continue on-failure)
      (and (options/continue-if? on-failure) (boolean ((second on-failure) (:errors bucket))))))

(defn count-errors
  "\"1 error\", \"2 errors\"."
  [n]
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
