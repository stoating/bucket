(ns bucket.wrap
  "Plain functions as steps, traced, and lifted to take Buckets; and
   tracing existing code without changing it.

   - `step`   a plain function as a step (a function returning a Bucket): its
              value what f returns, its logs what f prints, its error what f
              throws. A Kleisli arrow: monad.error/attempting on the Bucket
              monad, with f's output captured.
   - `trace`  a step with its calls recorded: --> / <-- entries, nested for
              traced calls made inside it, the arguments and the return
              value (as the recording function keeps them, see bucket.record,
              with secrets redacted). monad.instrument/traced on the Bucket
              monad.
   - `wrap`   (bucketize (trace (step f))): the traced step lifted to take
              values or Buckets (bucket.monad/lift).
   - `wrap-ns` every function of a namespace, wrapped.
   - `trace!`, `untrace!`, `with-tracing`, `fill`: trace vars so that
              `fill` records their calls (bucket/trace! and bucket/fill
              document them).

   Reading on, top to bottom: each file is one level down.
   - bucket.wrap.arguments  reading and checking these functions' arguments
   - bucket.wrap.call       what step and trace put around the call of f
   - bucket.wrap.trace      swapping a var's function, for trace!
   - bucket.wrap.collect    what fill collects while it runs (over
                            collect.record and collect.returned)
   - bucket.wrap.recorder   each event of a traced call as a log entry (wrap)
   - bucket.wrap.returning  what the returning: entry of a call holds
   - bucket.wrap.entries    the entries of one call, for wrap and fill alike
   - bucket.wrap.snapshot  what an entry keeps of a value
   - bucket.wrap.capture    printed output, line by line"
  (:require [bucket.types :refer [AnyFn Bucket BucketFn FillOptions StepOptions Thunk TraceOptions TraceTarget Var WrapOptions keyword-options]]
            [bucket.monad :as bucket-monad]
            [bucket.core.type :as type]
            [monad.error :as error]
            [monad.instrument :as instrument]
            [bucket.util.format :as format]
            [bucket.opts :as opts]
            [bucket.util.output :as output]
            [bucket.util.vars :as vars]
            [bucket.core.options :as options]
            [bucket.wrap.arguments :as arguments]
            [bucket.wrap.call :as call]
            [bucket.wrap.collect :as collect]
            [bucket.wrap.returning :as returning]
            [bucket.wrap.trace :as trace]))

(defn step
  "The plain function `f` as a step, a function returning a Bucket: its
   value is what f returns, its logs the lines f printed, its error what f
   threw. A Bucket f returns is joined. Marked arguments reach f still
   marked, unless :unwrap-secrets? true.
   See bucket/step for the options."
  {:malli/schema [:=> [:cat AnyFn (keyword-options StepOptions)] BucketFn]}
  [f & args]
  (let [{:keys [capture-stdout? throw-if record-fn fn-name unwrap-secrets?]
         :or {capture-stdout? true unwrap-secrets? false}
         :as given} (opts/keyword-args "step" args)]
    (options/check-options! "step" arguments/step-keys (or given {}))
    (let [fname (or fn-name (format/fn-name f))
          arrow (error/attempting call/step-monad f (type/attempt-fn throw-if))
          run (fn [xs]
                (let [[made printed] (output/capturing capture-stdout? (fn [] (apply arrow xs)))]
                  (call/with-output made fname record-fn printed)))]
      (call/named (fn [& xs] (call/unwrapping-secrets unwrap-secrets? run xs))
                  fname f))))

(defn trace
  "The step `f` with each call recorded in the Bucket it returns: --> name,
   args:, then f's own logs, returning: (or the errors, on a failure) and
   <-- name, nested under a traced call it is called from. See bucket/trace
   for the options."
  {:malli/schema [:=> [:cat BucketFn (keyword-options TraceOptions)] BucketFn]}
  [f & args]
  (let [{:keys [record-fn fn-name throw-if] :as given} (opts/keyword-args "trace" args)]
    (options/check-options! "trace" arguments/trace-keys (or given {}))
    (let [fname (or fn-name (format/fn-name f))]
      (call/named (fn [& xs]
                    (if-let [filling collect/*trace*]
                      ;; inside fill, recorded as a traced var's call is: --> as it starts, so :stream-fn has it then
                      (let [[ret failure] ((type/attempt-fn throw-if)
                                           (fn [] (collect/traced-call (cond-> filling
                                                                         record-fn (assoc :record-fn record-fn))
                                                                       fname (returning/show-return-of f) f xs)))]
                        (if failure (type/caught-failure failure) ret))
                      (apply (instrument/traced call/trace-monad f (call/traced-options f fname record-fn throw-if)) xs)))
                  fname f))))

(defn- wrapped-fn
  "(bucketize (trace (step f))), with wrap's options shared out."
  {:malli/schema [:=> [:cat AnyFn WrapOptions] BucketFn]}
  [f {:keys [meta-fn grab-if fn-name record-fn] :or {meta-fn merge grab-if (complement type/bucket?)} :as opts}]
  (arguments/check-wrap-opts! opts)
  (let [fname (or fn-name (format/fn-name f))
        step-options (-> opts
                         (select-keys [:capture-stdout? :throw-if :record-fn :unwrap-secrets?])
                         (assoc :fn-name fname))
        made-step (apply step f (apply concat step-options))
        traced (apply trace made-step (cond-> [:fn-name fname]
                                        record-fn (into [:record-fn record-fn])
                                        (contains? opts :throw-if) (into [:throw-if (:throw-if opts)])))]
    (call/named (bucket-monad/lift-as "wrap" traced {:meta-fn meta-fn :grab-if grab-if :throw-if any?})
                fname f)))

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
   bucket is grabbed (see :grab-if).

   Values marked with `bucket.log.secret/mark` are logged as <redacted> and,
   by default, passed to `f` still marked, so nothing can leak: a function
   written for bucket keeps them marked until it uses them, and a plain
   function that needs the text fails rather than leak it. Pass
   {:unwrap-secrets? true} to give `f` the unwrapped values (at any depth of
   maps, vectors, sets and lists), for plain functions that use a secret.
   While `f` runs, the secrets' text is hidden from everything logged
   (printed output, nested wrap calls, the returning: line) and from error
   messages; after the call it isn't, so with it, if f returns the secret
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

   Every call records its log entries as data (see bucket.wrap.entries):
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
   - :grab-if            (default (complement bucket?))  a predicate on each
                                          argument: those it accepts are grabbed,
                                          the rest must be buckets.
                                          (constantly false) requires buckets;
                                          (constantly true) grabs buckets too, so
                                          a bucket reaches f as a value
   - :meta-fn            (default merge)   combine arguments' and returned meta,
                                           called with them in order; see
                                           bucket.core.strategy
   - :fn-name            (default: from f) the name shown in the --> / <-- lines
                                          and skip warnings, e.g. \"abs\"; by
                                          default f's :name metadata or a name
                                          rebuilt from its class (see
                                          bucket.util.format/fn-name)
   - :throw-if           (default none)   a predicate on an exception: truthy
                                          lets it propagate, else it becomes
                                          an error; any? lets all through
   - :capture-stdout?   (default true)   record printed output as log lines; false lets it through
   - :record-fn          (default (bucket.record/standard)) what is recorded
                                          of each argument list, printed line
                                          and returned value, e.g.
                                          (record/standard :return? false)
   - :unwrap-secrets?    (default false)  false: f gets marked arguments still
                                          marked | true: f gets their plain
                                          values, for plain functions that use a
                                          secret; logs and errors still show
                                          <redacted> (see above)

   Examples:
   ```clojure
   (wrap / 10 4)                                  ; => Bucket :value 5/2
   (wrap + (grab 1) 2)                            ; buckets and values mix
   (wrap {:fn-name \"add\"} + 1 2)
   (def safe-div (wrap /))
   (safe-div 10 4)
   (bucket/pass (grab 5) (wrap inc))              ; a wrapped fn works as a step
   ```"
  {:malli/schema [:=> [:cat [:? WrapOptions] AnyFn [:* :any]] [:or Bucket BucketFn]]}
  [& args]
  (let [[opts f & more] (arguments/split-options args)]
    (arguments/check-wrappable! opts f)
    (let [g (wrapped-fn f opts)]
      (if (empty? more)
        g
        (apply g more)))))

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
   traced later (see `trace!`) is the one called. Macros,
   multimethods and plain values are left out; the namespace must be loaded.

   ```clojure
   (def legacy (wrap-ns 'legacy.shop))
   (-> (grab \"pear:2\")
       (bucket/pass (:parse-line legacy))
       (bucket/pass (:line-total legacy)))
   ```"
  {:malli/schema [:function
                 [:=> [:cat :symbol] [:map-of :keyword BucketFn]]
                 [:=> [:cat WrapOptions :symbol] [:map-of :keyword BucketFn]]]}
  ([ns-sym]
   (wrap-ns {} ns-sym))
  ([opts ns-sym]
   (arguments/check-ns-target! ns-sym)
   (arguments/check-wrap-opts! opts)
   (->> ns-sym
        vars/function-vars
        (map (fn [v] [(vars/name-key v) (wrap (assoc opts :fn-name (arguments/var-fn-name v)) v)]))
        (into (sorted-map)))))

(defn trace!
  "bucket/trace!: funnel `targets` (vars or namespaces) so `fill` records their calls."
  {:malli/schema [:=> [:cat [:* TraceTarget]] [:vector Var]]}
  [& targets]
  (->> targets
       (mapcat trace/target->vars)
       distinct
       (remove trace/traced?)
       (mapv trace/trace-var!)))

(defn untrace!
  "Undo `trace!` for `targets`, or for every traced var: bucket/untrace!."
  {:malli/schema [:=> [:cat [:* TraceTarget]] [:vector Var]]}
  [& targets]
  (let [candidates (if (seq targets)
                     (mapcat trace/restorable-vars targets)
                     (seq (trace/traced-vars)))]
    (->> candidates
         distinct
         (filter trace/traced?)
         (mapv trace/untrace-var!))))

(defn with-tracing
  "`trace!` `targets` while calling `thunk`, then undo it: bucket/with-tracing."
  {:malli/schema [:=> [:cat [:sequential TraceTarget] Thunk] :any]}
  [targets thunk]
  (arguments/check-thunk! "with-tracing" thunk)
  (let [added (apply trace! targets)]
    (try
      (thunk)
      (finally
        (apply untrace! added)))))

(defn fill
  "bucket/fill: call `f` with `args`, recording its traced calls."
  {:malli/schema [:=> [:cat [:? [:maybe FillOptions]] AnyFn [:* :any]] Bucket]}
  [& arguments]
  (let [[opts f args] (arguments/split-fill-args arguments)]
    (arguments/check-callable! f)
    (arguments/check-fill-opts! opts)
    (collect/filled opts (fn [] (apply f args)))))
