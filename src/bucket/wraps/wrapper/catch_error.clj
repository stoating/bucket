(ns bucket.wraps.wrapper.catch-error
  (:require [bucket.error.entry :as error-entry]))

(defn catch-error
  "Wrap a function to catch exceptions and turn them into bucket errors.

   Args:
   - f: function (call-bucket -> Bucket)

   Returns: wrapped function. On exception it returns the incoming bucket with
            :value nil and :error set, so :id, :name, :meta and :logs survive."
  [f]
  (let [wrapped (fn [bucket]
                  (try
                    (f bucket)
                    (catch Exception e
                      (assoc bucket
                             :value nil
                             :error (error-entry/make e)))))]
    (with-meta wrapped (meta f))))
