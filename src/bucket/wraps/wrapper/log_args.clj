(ns bucket.wraps.wrapper.log-args
  (:require [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]))

(defn log-args
  "Wrap a function to log its arguments before execution.

   The incoming call bucket's :value is the argument vector (see `bucket.wrap/wrap`),
   so this logs e.g. \"args: [1 2]\".

   Args:
   - f: function (call-bucket -> Bucket)
   - :check-secrets (optional keyword arg) if true, redact the whole line when it
     looks password-like (default true)
   - :secret-keys (optional keyword arg) set of map keys whose values are always
     replaced with <redacted>, at any depth; combined with
     `bucket.log.secret/*secret-keys*` (default #{})

   Returns: wrapped function that logs arguments and delegates to f."
  [f & {:keys [check-secrets secret-keys]
        :or {check-secrets true
             secret-keys #{}}}]
  (let [wrapped (fn [bucket]
                  (let [logs (:logs bucket [])
                        base-indent (entry/next-indent logs)
                        flagged (into secret/*secret-keys* secret-keys)
                        args (secret/redact-keys (:value bucket) flagged)
                        args-logs (log/log logs
                                           (str "args: " (pr-str args))
                                           :indent base-indent
                                           :check-secrets check-secrets
                                           :indent-next base-indent)
                        response (f (assoc bucket :logs args-logs))]
                    (if (and (map? response)
                             (nil? (:logs response)))
                      (assoc response :logs args-logs)
                      response)))]
    (with-meta wrapped (meta f))))
