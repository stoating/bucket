(ns bucket.wrap
  "Plain functions as steps, traced, and lifted to take Buckets.

   Three pieces, each one idea:
   - `step`   a plain function as a step (a function returning a Bucket): its
              value what f returns, its logs what f prints, its error what f
              throws. A Kleisli arrow: monad.error/attempting on the Bucket
              monad, with f's output captured.
   - `trace`  a step with its calls recorded: --> / <-- entries, nested for
              traced calls made inside it, the arguments and the return
              value (as the recording function keeps them, see bucket.record,
              with secrets redacted). monad.instrument/traced on the Bucket
              monad; bucket.wrap.recorder turns its events into log entries.
   - `wrap`   (bucketize (trace (step f))): the traced step lifted to take
              values or Buckets (bucket.core.monad/lift).

   `wrap-ns` wraps every function of a namespace."
  (:require [bucket.core.monad :as bucket-monad]
            [bucket.core.step :as step]
            [bucket.core.type :as type]
            [bucket.core.strategy :as strategy]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.record.standard :as record]
            [bucket.wrap.recorder :as recorder]
            [clojure.string :as str]
            [monad]
            [monad.error :as error]
            [monad.instrument :as instrument]
            [util.format :as format]
            [util.opts :as opts]
            [util.vars :as vars]))

(defn check-fn-name!
  "Validate a :fn-name option: a non-blank string."
  [op v]
  (when-not (and (string? v) (not (str/blank? v)))
    (throw (ex-info (str op ": :fn-name must be a non-blank string, got " (pr-str v))
                    {:option :fn-name :value v})))
  v)

(defn- named
  "`g` carrying the name `fname`, and the :bucket/show-return of `f` (a var
   or a function with metadata), so whatever wraps g next sees them."
  [g fname f]
  (with-meta g (cond-> {:name fname}
                 (recorder/show-return-of f) (assoc :bucket/show-return (recorder/show-return-of f)))))

;;; step: a plain function as a step

(def ^:private step-keys
  #{:capture-stdout? :throw-if :record-fn :fn-name :unmark-args})

(def ^:private step-monad
  "The Bucket monad a step's result is made in: exceptions left to
   `attempting`, so :throw-if lets them propagate."
  (bucket-monad/monad-with {:op "step" :log-skip? false :catch? false}))

(defn- printing
  "Call `thunk`: [what it returns, the non-blank lines it printed]. With
   `capture?` false the output goes where it always does, and no lines."
  [capture? thunk]
  (if capture?
    (let [captured (java.io.StringWriter.)
          made (binding [*out* (java.io.PrintWriter. captured true)]
                 (thunk))]
      [made (->> (str captured)
                 str/split-lines
                 (remove str/blank?))])
    [(thunk) []]))

(defn- output-logs
  "The log entries for the `lines` the function `fname` printed, at the
   current depth, as `record-fn` keeps them (secrets redacted)."
  [fname record-fn lines]
  (reduce (fn [logs line]
            (if-let [kept (recorder/recorded record-fn {:kind :output :fn fname :depth entry/*depth* :value line})]
              (entry/append logs kept)
              logs))
          []
          lines))

(defn- unmarking
  "Call (run args) with marked arguments unwrapped, the revealed strings
   hidden from every log and error entry made while it runs; with `unmark?`
   false, with the arguments as they are."
  [unmark? run args]
  (let [[plain revealed] (if unmark? (secret/reveal-all (vec args)) [args []])]
    (if (empty? revealed)
      (run args)
      (secret/with-revealed revealed (fn [] (run plain))))))

(defn- check-step-opts! [options]
  (opts/check! "step" step-keys options)
  (when (contains? options :fn-name) (check-fn-name! "step" (:fn-name options)))
  (when (contains? options :unmark-args)
    (opts/check-choice! "step" :unmark-args [:auto :never] (:unmark-args options)))
  (step/check-booleans! "step" [:capture-stdout?] options)
  (when (contains? options :throw-if) (step/check-throw-if! "step" (:throw-if options)))
  (record/check-record-fn! "step" (:record-fn options)))

(defn step
  "The plain function `f` as a step, a function returning a Bucket: its
   value is what f returns, its logs the lines f printed, its error what f
   threw. A Bucket f returns is joined. Marked arguments reach f still
   marked, unless :unmark-args :auto.
   See bucket/step for the options."
  [f & args]
  (let [{:keys [capture-stdout? throw-if record-fn fn-name unmark-args]
         :or {capture-stdout? true unmark-args :never}
         :as options} (opts/keyword-args "step" args)]
    (check-step-opts! (or options {}))
    (let [fname (or fn-name (format/fn-name f))
          arrow (error/attempting step-monad f (step/attempt-fn throw-if))
          run (fn [xs]
                (let [[made printed] (printing capture-stdout? (fn [] (apply arrow xs)))
                      joined (if (type/bucket? (:value made))
                               (monad/join step-monad made)
                               made)]
                  (update joined :logs (fn [logs] (into (output-logs fname record-fn printed) logs)))))]
      (named (fn [& xs] (unmarking (not= :never unmark-args) run xs))
             fname f))))

;;; trace: a step, with its calls recorded

(def ^:private trace-keys
  #{:record-fn :fn-name :throw-if})

(def ^:private trace-monad
  "The Bucket monad a traced call runs in: silent skips, meta merged, and
   exceptions left to traced's :attempt (so :throw-if lets them
   propagate)."
  (bucket-monad/monad-with {:op "trace" :log-skip? false :catch? false}))

(defn- check-trace-opts! [options]
  (opts/check! "trace" trace-keys options)
  (when (contains? options :fn-name) (check-fn-name! "trace" (:fn-name options)))
  (when (contains? options :throw-if) (step/check-throw-if! "trace" (:throw-if options)))
  (record/check-record-fn! "trace" (:record-fn options)))

(defn- traced-options
  "The options for monad.instrument/traced, for a call of step `f`, named
   `fname`, recorded with `record-fn`, made now; exceptions (from f or from
   recording it) caught, unless the :throw-if predicate `throw-if` lets
   them through."
  [f fname record-fn throw-if]
  (let [place (recorder/layout [])]
    {:name fname
     :entry (recorder/entry place fname (recorder/show-return-of f) record-fn)
     :around (recorder/around place fname)
     :result (partial recorder/result (partial monad/pure trace-monad))
     :capture-stdout? false
     :attempt (step/attempt-fn throw-if)}))

(defn trace
  "The step `f` with each call recorded in the Bucket it returns: --> name,
   args:, then f's own logs, returning: (or the errors, on a failure) and
   <-- name, nested under a traced call it is called from. See bucket/trace
   for the options."
  [f & args]
  (let [{:keys [record-fn fn-name throw-if] :as options} (opts/keyword-args "trace" args)]
    (check-trace-opts! (or options {}))
    (let [fname (or fn-name (format/fn-name f))]
      (named (fn [& xs]
               (apply (instrument/traced trace-monad f (traced-options f fname record-fn throw-if)) xs))
             fname f))))

;;; wrap: a step, traced, lifted

(def ^:private wrap-keys
  #{:throw-if :capture-stdout? :meta :grab-args :unmark-args :fn-name :record-fn})

(defn- check-wrap-opts! [{:keys [meta fn-name unmark-args] :or {meta :merge} :as options}]
  (step/check-step-opts! "wrap" wrap-keys options)
  (when (contains? options :fn-name) (check-fn-name! "wrap" fn-name))
  (when (contains? options :unmark-args)
    (opts/check-choice! "wrap" :unmark-args [:auto :never] unmark-args))
  (step/check-booleans! "wrap" [:capture-stdout?] options)
  (when (contains? options :throw-if) (step/check-throw-if! "wrap" (:throw-if options)))
  (record/check-record-fn! "wrap" (:record-fn options))
  (strategy/check-meta! "wrap" meta))

(defn- wrapped-fn
  "(bucketize (trace (step f))), with wrap's options shared out."
  [f {:keys [meta grab-args fn-name record-fn] :or {meta :merge grab-args :auto} :as options}]
  (check-wrap-opts! options)
  (let [fname (or fn-name (format/fn-name f))
        step-options (-> options
                         (select-keys [:capture-stdout? :throw-if :record-fn :unmark-args])
                         (assoc :fn-name fname))
        made-step (apply step f (apply concat step-options))
        traced (apply trace made-step (cond-> [:fn-name fname]
                                        record-fn (into [:record-fn record-fn])
                                        (contains? options :throw-if) (into [:throw-if (:throw-if options)])))]
    (named (bucket-monad/lift-as "wrap" traced {:meta meta :grab-args grab-args :throw-if any?})
           fname f)))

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

   Values marked with `bucket.log.secret/mark` are logged as <redacted> and,
   by default, passed to `f` still marked, so nothing can leak: a function
   written for bucket keeps them marked until it uses them, and a plain
   function that needs the text fails rather than leak it. Pass
   {:unmark-args :auto} to give `f` the unwrapped values (at any depth of
   maps, vectors, sets and lists), for plain functions that use a secret.
   While `f` runs, the secrets' text is hidden from everything logged
   (printed output, nested wrap calls, the returning: line) and from error
   messages; after the call it isn't, so with :auto, if f returns the secret
   or keeps it in its value, the value holds it. Strings shorter than 4
   characters are only hidden where they are a whole value.

   `f` receives the values and may return either a plain value or a
   Bucket (its value, errors and logs are taken and its meta combined, as with
   `bucket/pass`).

   The result keeps the first argument bucket's :id and :name, combines every
   argument's :meta, and accumulates all logs (entries from arguments other
   than the first are tagged with :bucket). If any argument has errors, `f` is
   not called and the result carries all of them.

   This is (bucketize (trace (step f))): `step` makes f a step (its output
   logged, its exceptions errors, marked arguments unwrapped only when
   asked), `trace`
   records the call, `bucketize` lets it take values or buckets.

   Every call records its log entries as data (see bucket.wrap.recorder):
   --> f, args: [...], what f printed, returning: ..., <-- f. What is kept
   of the arguments, printed lines and returned value is the recording
   function's choice (:record-fn, bucket.record/standard by default: all of
   it, whole). Secrets never get into them: besides marked values and
   flagged keys, the values of keys named like :password or :api-key and
   the passwords in URLs are redacted (bucket.log.secret/redact-likely).
   What the returning: line holds of the value is f's own choice when it
   (or its var) carries :bucket/show-return metadata, (fn [value] shown).
   What is printed of the entries, and how, is up to the log function of
   spill and bucket.log/print (bucket.log/standard by default).

   Options:
   - :grab-args          (default :auto)  how arguments become buckets:
                                          :auto   grab each one that isn't a bucket
                                          :never  require buckets; others throw
                                          :always grab every argument, so a bucket
                                                  reaches f as a value
   - :meta               (default :merge)  combine arguments' and returned meta;
                                           see bucket.core.strategy
   - :fn-name            (default: from f) the name shown in the --> / <-- lines
                                          and skip warnings, e.g. \"abs\"; by
                                          default f's :name metadata or a name
                                          rebuilt from its class (see
                                          util.format/fn-name)
   - :throw-if           (default none)   a predicate on an exception: truthy
                                          lets it propagate, else it becomes
                                          an error; any? lets all through
   - :capture-stdout?   (default true)   record printed output as log lines; false lets it through
   - :record-fn          (default (bucket.record/standard)) what is recorded
                                          of each argument list, printed line
                                          and returned value, e.g.
                                          (record/standard :return? false)
   - :unmark-args        (default :never) :never pass marked arguments as they
                                          are | :auto pass them unwrapped, for
                                          plain functions that use a secret
                                          (see above)

   Examples:
   ```clojure
   (wrap / 10 4)                                  ; => Bucket :value 5/2
   (wrap + (grab 1) 2)                            ; buckets and values mix
   (wrap {:fn-name \"add\"} + 1 2)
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
(defn- var-fn-name
  "The name wrap shows for the function of var `v`: \"my.ns/f\"."
  [v]
  (let [{:keys [ns name]} (meta v)]
    (str (ns-name ns) "/" name)))

(defn- check-ns-target! [ns-sym]
  (when-not (symbol? ns-sym)
    (throw (ex-info (str "wrap-ns: expected a namespace name (a symbol), got " (type/type-name ns-sym))
                    {:ns ns-sym}))))

(defn wrap-ns
  "Every function of a namespace, wrapped: a map from each public function's
   name (a keyword) to (wrap opts f): (:parse-line steps).

   Forms:
   - (wrap-ns 'my.ns)
   - (wrap-ns opts 'my.ns)    options as for `wrap`, used for every function

   The namespace itself doesn't change: its functions keep calling each other
   with plain values, so code that uses them works as before. The map holds
   steps for new code: each takes plain values or buckets and returns a
   traced bucket. They call through the var, so a function redefined or
   traced later (see bucket.wrap.trace/trace!) is the one called. Macros,
   multimethods and plain values are left out; the namespace must be loaded.

   ```clojure
   (def legacy (wrap-ns 'legacy.shop))
   (-> (grab \"pear:2\")
       (bucket/pass (:parse-line legacy))
       (bucket/pass (:line-total legacy)))
   ```"
  ([ns-sym]
   (wrap-ns {} ns-sym))
  ([opts ns-sym]
   (check-ns-target! ns-sym)
   (check-wrap-opts! opts)
   (->> ns-sym
        vars/function-vars
        (map (fn [v] [(vars/name-key v) (wrap (assoc opts :fn-name (var-fn-name v)) v)]))
        (into (sorted-map)))))
