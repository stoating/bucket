(ns bucket.monad.recover
  "Failing and recovering, the Bucket monad's MonadError: what throw-error
   records, and catch-error (bucket/recover) replacing a failure with the
   bucket a handler returns, with its :recover-if option. Used by bucket.monad."
  (:require [bucket.types :refer [Bucket ErrorEntry ErrorHandler ErrorValue Errors MetaFn RecoverIf]]
            [bucket.opts :as opts]
            [clojure.string]
            [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as log-entry]
            [bucket.monad.run :as run]))

(defn- caught-entry
  "What throw-error records for `error`: an exception as a caught entry, anything else as is."
  {:malli/schema [:=> [:cat ErrorValue] ErrorValue]}
  [error]
  (if (instance? Throwable error)
    (error-entry/caught error)
    error))

(defn thrown
  "throw-error's failed bucket: `error` is an exception, a message, an entry, or a vector of them."
  {:malli/schema [:=> [:cat :any] Bucket]}
  [error]
  (if (sequential? error)
    (apply type/failure (map caught-entry error))
    (type/failure (caught-entry error))))

(defn covers-every-error?
  "True when `recover-if` accepts every error of `bucket`."
  {:malli/schema [:=> [:cat RecoverIf Bucket] :boolean]}
  [recover-if bucket]
  (every? (fn [error] (boolean (recover-if error))) (:errors bucket)))

(defn log-recovered
  "Append an :info log entry to `bucket` recording recovery from `errors`."
  {:malli/schema [:=> [:cat Bucket Errors] Bucket]}
  [bucket errors]
  (let [descriptions (->> errors
                          (map error-entry/describe)
                          (clojure.string/join "; "))]
    (log-entry/append bucket {:level :info
                              :value (str "recovered from " (run/count-errors (count errors))
                                          ": " descriptions)})))

(defn- handler-not-a-bucket
  {:malli/schema [:=> [:cat :any] ErrorEntry]}
  [ret]
  (error-entry/misuse (str "recover: the handler must return a bucket (use grab), but it returned "
                           (opts/type-name ret))))

(defn- replace-failure
  "`bucket` continued with the handler's bucket `ret` in place of `errors`, logging the recovery when `log-recovery?`."
  {:malli/schema [:=> [:cat Bucket Bucket Errors MetaFn :boolean] Bucket]}
  [bucket ret errors meta-fn log-recovery?]
  (-> bucket
      (assoc :errors [])
      (cond-> (and log-recovery? (not (type/failed? ret))) (log-recovered errors))
      (run/continue-with ret meta-fn)))

(defn recover-with
  "catch-error for Buckets. A handler that throws or returns a non-bucket
   adds that error to the original ones."
  {:malli/schema [:=> [:cat Bucket ErrorHandler MetaFn :boolean] Bucket]}
  [bucket handler meta-fn log-recovery?]
  (if-not (type/failed? bucket)
    bucket
    (let [errors (:errors bucket)
          [ret failure] (type/attempt (fn [] (handler errors)))]
      (cond
        failure (type/fail-caught bucket failure)
        (not (type/bucket? ret)) (type/fail bucket (handler-not-a-bucket ret))
        :else (replace-failure bucket ret errors meta-fn log-recovery?)))))
