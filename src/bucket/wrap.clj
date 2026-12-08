(ns bucket.wrap
  "Call plain functions on Buckets, with tracing, error capture and stdout capture.

   `(wrap f b1 b2 ...)` unpacks the buckets' values, calls `(f v1 v2 ...)` and
   returns a Bucket. Along the way it:
   - short-circuits if any input bucket already carries an error
   - converts thrown exceptions into the bucket's :error
   - logs the arguments (with optional secret redaction)
   - emits --> / <-- trace lines, nested for wrapped calls made inside `f`
   - captures anything `f` prints into the logs"
  (:require [bucket :as bucket]
            [bucket.wraps.compose :as compose]
            [bucket.wraps.wrapper.log-function :as log-function]))

(defn- append-logs
  "Append `logs` to `acc`, skipping entries `acc` already holds. Buckets derived
   from one another (e.g. b2 = (pass b1 ...)) share a log prefix, so passing both
   to one call must not duplicate it."
  [acc logs]
  (let [n (count acc)]
    (cond
      (and (>= (count logs) n) (= acc (subvec logs 0 n))) logs
      (and (< (count logs) n) (= logs (subvec acc 0 (count logs)))) acc
      :else (into acc logs))))

(defn- combine-args
  "Fold argument buckets into one call bucket whose :value is the vector of
   their values. Identity (:id, :name) comes from the first bucket, :meta is
   merged left to right, logs are concatenated without duplication. Stops at
   the first bucket carrying an error and returns that error."
  [buckets]
  (if (empty? buckets)
    (bucket/grab [])
    (reduce (fn [acc b]
              (let [acc (-> acc
                            (update :value conj (:value b))
                            (update :meta merge (:meta b))
                            (update :logs append-logs (vec (:logs b))))]
                (if (first (:error b))
                  (reduced (assoc acc :value nil :error (:error b)))
                  acc)))
            (assoc (first buckets) :value [] :meta {} :logs [] :error [nil nil])
            buckets)))

(defn- ->action
  "Adapt plain `f` to the wrapper pipeline: call-bucket in, Bucket out.

   `f` may return a plain value (becomes :value) or a Bucket, whose :value,
   :error and :meta are taken and whose logs are appended, like `pass`."
  [f]
  (with-meta
    (fn [call]
      (let [ret (apply f (:value call))]
        (if (bucket/bucket? ret)
          (-> call
              (assoc :value (:value ret) :error (:error ret))
              (update :meta merge (:meta ret))
              (update :logs into (:logs ret)))
          (assoc call :value ret))))
    {:name (log-function/fn-name f)}))

(defn- check-buckets!
  [buckets]
  (doseq [[i b] (map-indexed vector buckets)]
    (when-not (bucket/bucket? b)
      (throw (ex-info (str "wrap: argument " i " is not a bucket; wrap plain values with (bucket/grab x)")
                      {:index i :arg b})))))

(defn- wrapped-fn
  [f opts]
  (let [pipeline (compose/wrappers (->action f) opts)]
    (with-meta
      (fn [& buckets]
        (check-buckets! buckets)
        (let [call (combine-args buckets)]
          (if (first (:error call))
            call
            (pipeline call))))
      {:name (log-function/fn-name f)})))

(defn wrap
  "Call a plain function on the values inside buckets, returning a Bucket.

   Forms:
   - (wrap f b1 b2 ...)        call now with default options
   - (wrap f opts b1 b2 ...)   call now with options
   - (wrap f)                  return (fn [& buckets] ...) for later use
   - (wrap f opts)             same, with options
   A zero-argument `f` is called as ((wrap f)).

   `opts` is any map that is not a bucket. Arguments after `f`/`opts` must be
   buckets; use (bucket/grab x) for plain values.

   `f` receives the unwrapped values and may return either a plain value or a
   Bucket (its logs, error and meta are merged in, as with `bucket/pass`).

   The result keeps the first argument bucket's :id and :name, merges every
   argument's :meta, and accumulates all logs. If any argument carries an error,
   `f` is not called and that error is returned.

   Options (forwarded to `bucket.wraps.compose/wrappers`):
   - :catch-error?       (default true)   exceptions become the bucket's :error
   - :log-args?          (default true)   log \"args: [v1 v2 ...]\"
   - :args-check-secrets (default true)   redact password-like args
   - :secret-keys        (default #{})    map keys whose values are always logged
                                          as <redacted>, at any depth (see also
                                          `bucket.log.secret/flag-keys!`)
   - :log-function?      (default true)   --> / <-- trace lines
   - :spacing            (default 4)      indent per nesting level
   - :redirect-stdout?   (default true)   capture printed output into logs
   - :redirect-mode      (default :basic) or :depth-aware
   - :stack-exclude      (default {})     see redirect-stdout

   Examples:
   ```clojure
   (wrap + (grab 1) (grab 2))                           ; => Bucket :value 3
   (wrap + {:log-args? false} (grab 1) (grab 2))
   (def add (wrap +))
   (add (grab 1) (grab 2))
   (bucket/pass (grab 5) #(wrap * (grab %) (grab 2)))   ; inside a chain
   ```"
  [f & args]
  (let [[opts buckets] (if (and (map? (first args))
                                (not (bucket/bucket? (first args))))
                         [(first args) (rest args)]
                         [{} args])
        g (wrapped-fn f opts)]
    (if (empty? buckets)
      g
      (apply g buckets))))
