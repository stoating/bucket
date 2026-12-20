(ns bucket.monad.recover
  "Failing and recovering, the Bucket monad's MonadError: what throw-error
   records, and catch-error (bucket/recover) replacing a failure with the
   bucket a handler returns, with its :when option. Used by bucket.monad."
  (:require [clojure.string]
            [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as log-entry]
            [bucket.monad.run :as run]))

(defn- caught-entry
  "What throw-error records for `error`: an exception as a caught entry, anything else as is."
  [error]
  (if (instance? Throwable error)
    (error-entry/caught error)
    error))

(defn thrown
  "throw-error's failed bucket: `error` is an exception, a message, an entry, or a vector of them."
  [error]
  (if (sequential? error)
    (apply type/failure (map caught-entry error))
    (type/failure (caught-entry error))))

(defn check-when!
  "Throw unless recover's :when is a function. A keyword is refused: :when
   :reported would look up :reported in each entry and never match."
  [op pred]
  (when-not (fn? pred)
    (throw (ex-info (str op ": :when must be a function of one error entry, such as "
                         "bucket.error/reported?, got " (type/type-name pred))
                    {:option :when}))))

(defn covers-every-error?
  "True when `pred` (nil: any error) accepts every error of `bucket`."
  [pred bucket]
  (or (nil? pred)
      (every? pred (:errors bucket))))

(defn log-recovered
  "Append an :info log entry to `bucket` recording recovery from `errors`."
  [bucket errors]
  (let [descriptions (->> errors
                          (map error-entry/describe)
                          (clojure.string/join "; "))]
    (log-entry/append bucket {:level :info
                              :value (str "recovered from " (run/count-errors (count errors))
                                          ": " descriptions)})))

(defn- handler-not-a-bucket [ret]
  (error-entry/misuse (str "recover: the handler must return a bucket (use grab), but it returned "
                           (type/type-name ret))))

(defn- replace-failure
  "`bucket` continued with the handler's bucket `ret` in place of `errors`, logging the recovery when `log-recovery?`."
  [bucket ret errors meta-strategy log-recovery?]
  (-> bucket
      (assoc :errors [])
      (cond-> (and log-recovery? (not (type/failed? ret))) (log-recovered errors))
      (run/continue-with ret meta-strategy)))

(defn recover-with
  "catch-error for Buckets. A handler that throws or returns a non-bucket
   adds that error to the original ones."
  [bucket handler meta-strategy log-recovery?]
  (if-not (type/failed? bucket)
    bucket
    (let [errors (:errors bucket)
          [ret failure] (type/attempt (fn [] (handler errors)))]
      (cond
        failure (type/fail-caught bucket failure)
        (not (type/bucket? ret)) (type/fail bucket (handler-not-a-bucket ret))
        :else (replace-failure bucket ret errors meta-strategy log-recovery?)))))
