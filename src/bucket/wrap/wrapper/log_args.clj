(ns bucket.wrap.wrapper.log-args
  "The log-args wrapper of wrap's pipeline: the args: line."
  (:require [bucket.core.type :as type]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]))

(defn- render-args
  "The argument vector `args` as text, within `limits` and with secrets redacted."
  [args limits secret-keys]
  (limit/render args
                (apply limit/resolve-limits limits)
                (fn [value] (secret/redact value secret-keys))
                pr-str))

(defn- append-args-line
  "`logs` with the args: line appended; the entries after it keep its indent."
  [logs text check-secrets?]
  (let [indent (entry/next-indent logs)]
    (log/log logs (str "args: " text)
             :indent indent
             :check-secrets? check-secrets?
             :indent-next indent)))

(defn- keep-logs
  "`response` with `logs` when it came back without any."
  [response logs]
  (if (and (map? response) (nil? (:logs response)))
    (assoc response :logs logs)
    response))

(defn log-args
  "Wrap a function to log its arguments before execution.

   The incoming call bucket's :value is the argument vector (see `bucket.wrap/wrap`),
   so this logs e.g. \"args: [1 2]\".

   Args:
   - f: function (call-bucket -> Bucket)
   - :check-secrets? (optional keyword arg) if true, redact the whole line when it
     looks password-like (default true)
   - :secret-keys (optional keyword arg) set of map keys whose values are always
     replaced with <redacted>, at any depth; combined with
     `bucket.log.secret/*secret-keys*` (default #{})
   - :limits (optional keyword arg) overrides layered on
     `bucket.log.limit/*limits*` at call time (each a map, false, or nil); see
     bucket.log.limit

   If logging the arguments throws (only possible when :realize makes it
   realize a lazy argument), the call fails with that error and f is not called.

   Returns: wrapped function that logs arguments and delegates to f."
  [f & {:keys [check-secrets? secret-keys limits]
        :or {check-secrets? true
             secret-keys #{}
             limits []}}]
  (let [wrapped (fn [bucket]
                  (let [logs (:logs bucket [])
                        [text failure] (type/attempt
                                        (fn [] (render-args (:value bucket) limits secret-keys)))]
                    (if failure
                      (type/fail bucket failure)
                      (let [args-logs (append-args-line logs text check-secrets?)]
                        (-> (f (assoc bucket :logs args-logs))
                            (keep-logs args-logs))))))]
    (with-meta wrapped (meta f))))
