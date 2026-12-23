(ns bucket.spouts.throwing
  "Throw functions: what spill does last, with the bucket printed. throw-when
   makes the standard one; failed-error and nil-value-error are what it
   throws. Used by bucket.spouts."
  (:require [bucket.types :refer [Bucket ThrowFn ThrowWhen Thrown]]
            [bucket.error.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.opts :as opts]))

(def ^:private choices
  [:never :error :nil :error-or-nil])

(defn failed-error
  "What a throw function throws for a bucket with errors: its message
   describes them, one line, with what looks like a secret redacted (as
   spill printed them)."
  {:malli/schema [:=> [:cat Bucket] Thrown]}
  [bucket]
  (ex-info (->> (:errors bucket)
                entry/describe-all
                secret/hide-secret-text
                (str "spill: the bucket failed: "))
           {:op :spill :throw :error :id (:id bucket)}))

(defn nil-value-error
  "What a throw function throws for a bucket whose value is nil."
  {:malli/schema [:=> [:cat Bucket] Thrown]}
  [bucket]
  (ex-info "spill: the bucket's value is nil"
           {:op :spill :throw :nil :id (:id bucket)}))

(defn- throws-for-errors?
  {:malli/schema [:=> [:cat ThrowWhen] :boolean]}
  [when-to]
  (contains? #{:error :error-or-nil} when-to))

(defn- throws-for-nil?
  {:malli/schema [:=> [:cat ThrowWhen] :boolean]}
  [when-to]
  (contains? #{:nil :error-or-nil} when-to))

(defn throw-when
  "bucket.spouts/throw-when: a throw function throwing when the bucket has
   errors (:error), when its value is nil (:nil), when either (:error-or-nil,
   the errors first), or never (:never, the standard)."
  {:malli/schema [:function
                  [:=> [:cat] ThrowFn]
                  [:=> [:cat ThrowWhen] ThrowFn]]}
  ([]
   (throw-when :never))
  ([when-to]
   (opts/check-choice! "spouts/throw-when" :when choices when-to)
   (fn [bucket]
     (cond
       (and (throws-for-errors? when-to) (seq (:errors bucket)))
       (throw (failed-error bucket))

       (and (throws-for-nil? when-to) (nil? (:value bucket)))
       (throw (nil-value-error bucket)))
     nil)))
