(ns bucket.wrap.wrapper.catch-error
  "The catch-error wrapper of wrap's pipeline (see bucket.wrap.compose)."
  (:require [bucket.core.type :as type]))

(defn catch-error
  "Wrap a function to catch exceptions and turn them into bucket errors.
   What is caught follows `bucket.core.type/catchable?`: all exceptions plus
   AssertionError and StackOverflowError; JVM and linkage errors are rethrown.

   Args:
   - f: function (call-bucket -> Bucket)

   Returns: wrapped function. On exception it returns the incoming bucket with
            :value nil and the exception appended to :errors, so :id, :name,
            :meta and :logs survive."
  [f]
  (let [wrapped (fn [bucket]
                  (type/try-catching (fn [t] (type/fail bucket t))
                                     (fn [] (f bucket))))]
    (with-meta wrapped (meta f))))
