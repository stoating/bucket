(ns bucket.wraps.wrapper.catch-error
  (:require [bucket.core :as core]))

(defn catch-error
  "Wrap a function to catch exceptions and turn them into bucket errors.
   What is caught follows `bucket.core/catchable?`: all exceptions plus
   AssertionError and StackOverflowError; JVM and linkage errors are rethrown.

   Args:
   - f: function (call-bucket -> Bucket)

   Returns: wrapped function. On exception it returns the incoming bucket with
            :value nil and the exception appended to :errors, so :id, :name,
            :meta and :logs survive."
  [f]
  (let [wrapped (fn [bucket]
                  (core/try-catching #(core/fail bucket %)
                    (f bucket)))]
    (with-meta wrapped (meta f))))
