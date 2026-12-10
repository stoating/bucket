(ns bucket.wrap
  "Call plain functions on Buckets, with tracing, error capture and stdout capture.

   `(wrap f a b ...)` grabs plain arguments, unpacks the buckets' values, calls `(f v1 v2 ...)` and
   returns a Bucket. Along the way it:
   - short-circuits if any input bucket has errors (all of them are returned)
   - converts thrown exceptions into the bucket's :errors
   - logs the arguments (with optional secret redaction)
   - emits --> / <-- trace lines, nested for wrapped calls made inside `f`
   - captures anything `f` prints into the logs"
  (:require [bucket.core.step :as step]
            [bucket.core.type :as type]
            [bucket.log.limit :as limit]
            [bucket.core.strategy :as strategy]
            [bucket.wrap.compose :as compose]
            [bucket.wrap.wrapper.log-function :as log-function]
            [clojure.string :as str]))

(def ^:private wrap-keys
  #{:catch-error? :log-args? :log-return? :args-check-secrets :secret-keys :log-function?
    :spacing :redirect-stdout? :redirect-mode :stack-exclude :meta :log-skip? :grab-args
    :log-limits :args-limits :return-limits :unmark-args :fn-name})

(defn check-fn-name!
  "Validate a :fn-name option: a non-blank string."
  [op v]
  (when-not (and (string? v) (not (str/blank? v)))
    (throw (ex-info (str op ": :fn-name must be a non-blank string, got " (pr-str v))
                    {:option :fn-name :value v})))
  v)

(defn- ->action
  "Adapt plain `f` to the wrapper pipeline: call-bucket in, Bucket out.
   Exceptions are left to the catch-error wrapper (so :catch-error? false
   lets them propagate)."
  [f fname meta-strategy]
  (with-meta
    (fn [call] (step/invoke f call {:meta meta-strategy :catch? false}))
    {:name fname}))

(defn- check-wrap-opts! [{:keys [meta fn-name] :or {meta :merge} :as options}]
  (step/check-step-opts! "wrap" wrap-keys options)
  (when (contains? options :fn-name) (check-fn-name! "wrap" fn-name))
  (doseq [k [:log-limits :args-limits :return-limits]
          :when (contains? options k)]
    (limit/check! "wrap" k (get options k)))
  (strategy/check-meta! "wrap" meta))

(defn- skip-logged?
  "The :log-skip? option when given, else `step/*log-skips?*`."
  [log-skip?]
  (if (some? log-skip?) log-skip? step/*log-skips?*))

(defn- wrapped-fn
  [f {:keys [meta log-skip? grab-args fn-name] :or {meta :merge grab-args :auto} :as options}]
  (check-wrap-opts! options)
  (let [fname (or fn-name (log-function/fn-name f))
        pipeline (->> (dissoc options :meta :log-skip? :grab-args :fn-name)
                      (compose/wrappers (->action f fname meta)))]
    (with-meta
      (fn [& args]
        (let [buckets (step/grab-args "wrap" grab-args args)
              call (step/combine-args "wrap" buckets {:meta meta})]
          (if (type/failed? call)
            (step/skip call "wrap" fname (skip-logged? log-skip?))
            (pipeline call))))
      {:name fname})))

(defn- options-map?
  "Is `x` wrap's leading options map (a map that isn't a bucket)?"
  [x]
  (and (map? x) (not (type/bucket? x))))

(defn- split-options
  "wrap's arguments as [options f & args], with {} when no options were given."
  [args]
  (if (options-map? (first args))
    args
    (cons {} args)))

(defn- check-wrappable! [opts f]
  (when-not (ifn? f)
    (throw (ex-info (str "wrap: expected a function"
                         (when (seq opts) " after the options map")
                         ", got " (type/type-name f))
                    {:f f}))))

(defn wrap
  "Call a plain function on values or buckets, returning a Bucket.

   Forms:
   - (wrap f a b ...)          call now with default options
   - (wrap opts f a b ...)     call now with options
   - (wrap f)                  return (fn [& args] ...) for later use
   - (wrap opts f)             same, with options
   A zero-argument `f` is called as ((wrap f)).

   Options come first, before `f`: a leading map that isn't a bucket is the
   options map, and unknown option keys throw. So arguments are never mistaken
   for options: (wrap count {:a 1}) counts the map. A map used as the function
   itself needs an options map in front: (wrap {} {:a 1} :a).

   Arguments may be plain values or buckets: by default each one that isn't a
   bucket is grabbed (see :grab-args).

   Values marked with `bucket.log.secret/mark` are logged as <redacted> and
   passed to `f` unwrapped (at any depth of maps, vectors, sets and lists), so
   ordinary functions work on them. While `f` runs, the revealed strings are
   hidden from everything logged (printed output, nested wrap calls, the
   returning: line) and from error messages. The bucket's :value is f's result
   as is: if f returns the secret, the value holds it. Strings shorter than 4
   characters are only hidden where they are a whole value. See :unmark-args.

   `f` receives the unwrapped values and may return either a plain value or a
   Bucket (its value, errors and logs are taken and its meta combined, as with
   `bucket/pass`).

   The result keeps the first argument bucket's :id and :name, combines every
   argument's :meta, and accumulates all logs (entries from arguments other
   than the first are tagged with :bucket). If any argument has errors, `f` is
   not called and the result carries all of them.

   This is `bucket/bucketize` plus tracing, argument logging and stdout capture.

   Options:
   - :grab-args          (default :auto)  how arguments become buckets:
                                          :auto   grab each one that isn't a bucket
                                          :never  require buckets; others throw
                                          :always grab every argument, so a bucket
                                                  reaches f as a value
   - :meta               (default :merge)  combine arguments' and returned meta;
                                           see bucket.core.strategy
   - :log-skip?          (default true)   log a :warning when f is skipped
                                          because an argument failed
   - :fn-name            (default: from f) the name shown in the --> / <-- lines
                                          and skip warnings, e.g. \"abs\"; by
                                          default f's :name metadata or a name
                                          rebuilt from its class (see
                                          util.format/fn-name)
   - :catch-error?       (default true)   exceptions become :errors
   - :log-args?          (default true)   log \"args: [v1 v2 ...]\"
   - :log-return?        (default true)   log \"returning: <value>\", pretty-printed;
                                          not logged when the call failed
   - :log-limits         (default {})     size limits for the args: and returning:
                                          lines, layered on bucket.log.limit/*limits*:
                                          a map overriding some of :max-items 25,
                                          :max-depth 6, :max-string 200,
                                          :max-lines 40, :max-chars 4000 (nil turns
                                          one off), or false for no limits
   - :args-limits        (default {})     the same, for the args: line only
   - :return-limits      (default {})     the same, for the returning: line only
   - :args-check-secrets (default true)   redact password-like args
   - :secret-keys        (default #{})    map keys whose values are always logged
                                          as <redacted>, at any depth (see also
                                          `bucket.log.secret/flag-keys!`)
   - :log-function?      (default true)   --> / <-- trace lines
   - :spacing            (default 4)      indent per nesting level
   - :redirect-stdout?   (default true)   capture printed output into logs
   - :redirect-mode      (default :basic) or :depth-aware
   - :unmark-args        (default :auto)  :auto pass marked arguments unwrapped
                                          (see above) | :never pass them marked,
                                          for functions that deref them
   - :stack-exclude      (default {})     see redirect-stdout

   Examples:
   ```clojure
   (wrap / 10 4)                                  ; => Bucket :value 5/2
   (wrap + (grab 1) 2)                            ; buckets and values mix
   (wrap {:log-args? false} + 1 2)
   (def safe-div (wrap /))
   (safe-div 10 4)
   (bucket/pass (grab 5) (wrap inc))              ; a wrapped fn works as a step
   ```"
  [& args]
  (let [[opts f & more] (split-options args)]
    (check-wrappable! opts f)
    (let [g (wrapped-fn f opts)]
      (if (empty? more)
        g
        (apply g more)))))