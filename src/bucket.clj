(ns bucket
  "A Bucket contains:
   - :id     - a unique identifier string (ULID)
   - :name   - a name string, only present when one was given
   - :meta   - a metadata map (default: {})
   - :value  - any value or nil
   - :logs   - a vector of log entries (see bucket.log.entry)
   - :errors - a vector of error entries (see bucket.error.entry); the bucket
               has failed when this vector is non-empty

   Main helpers:
   - grab        - construct a Bucket (monad/pure)
   - pass        - chain a step that returns a Bucket (monad/bind)
   - brigade     - line steps up into one step (monad/>>)
   - stir-in     - apply a plain function to the value (monad/fmap)
   - consolidate - flatten a Bucket of a Bucket (monad/join)
   - gather      - combine Buckets into a Bucket of a vector (monad/sequence-m)
   - gather-with - call a step on each item and gather (monad/map-m)
   - bucketize   - turn a plain function of N args into one on N Buckets (monad/lift)
   - step        - turn a plain function into a step: output as logs, exceptions
                   as errors (monad.error/attempting)
   - trace       - record a step's calls: -->, args:, returning:, <--
   - recover     - replace a failure with the bucket a handler returns (catchError)
   - check       - fail the bucket when its value doesn't pass a predicate
   - fail, failed?, bucket?

   The monad names refer to bucket.monad, which builds these on the
   plain monad in `monad`.

   Failures never escape as exceptions from these helpers: they become :errors.
   Misuse that can be detected up front (unknown options, invalid strategies,
   non-bucket arguments) throws immediately.

   Output helpers live in bucket.spouts (spill, pour-in, drain-*), logging in
   bucket.log, wrap (step, traced, lifted) and wrap-ns in bucket.wrap. `print`
   and the tracing helpers (`trace!`, `fill`) are also here."
  (:refer-clojure :exclude [print])
  (:require [bucket.opts :as opts]
            [bucket.util.output :as output]
            [bucket.core.options :as options]
            [bucket.core.type :as type]
            [bucket.spouts.print :as print]
            [bucket.monad :as monad]
            [bucket.types :refer [AnyFn Bucket BucketFn BucketizeOptions CheckOptions ConsolidateOptions
                                  ErrorHandler ErrorValue FillOptions GatherOptions GrabOptions PassOptions
                                  Predicate PrintOptions PureFn RecoverOptions Step StepOptions Thunk
                                  TraceOptions TraceTarget Var bucket-of keyword-options]]
            [bucket.wrap :as wrap]))

(defn bucket?
  "True when `x` is a Bucket: a map carrying :id, :logs and :errors."
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (type/bucket? x))

(defn failed?
  "True when the bucket has errors (its :errors vector is non-empty)."
  {:malli/schema [:=> [:cat Bucket] :boolean]}
  [bucket]
  (type/failed? bucket))

(defn fail
  "Return `bucket` failed with the given errors appended and :value nil.
   Each error may be an exception, a message string, a map, or nil. With
   no errors, one :reported error without a message is added, as for nil,
   so the bucket is always failed."
  {:malli/schema [:=> [:cat Bucket [:* ErrorValue]] Bucket]}
  [bucket & errors]
  (apply type/fail bucket errors))

(defn pass
  "Pass the bucket's value to the next step (monadic bind).

   `f` takes the value and must return a Bucket. Its value and errors are taken,
   its logs appended. A failed bucket skips the step. If `f` throws, or returns
   something that is not a bucket, the result fails with an explanatory error.

   Options:
   - :meta-fn     combine this bucket's meta with the step's: called with
                  both, in order (default merge: the step's keys win)
   - :continue-if when the bucket already failed, call f on its value anyway
                  (keeping the errors) if this accepts every error entry,
                  e.g. bucket.error/reported?; (constantly true) always
                  (default (constantly false): skip f)
   A skipped step is logged as a :warning, an entry of :kind :skip (leave
   them out of printed logs with bucket.log/without).

   Example:
   ```clojure
   (-> (grab 5)
       (pass (fn [x] (grab (* x 2))))
       (pass (fn [x] (grab (inc x) :meta {:step 2})) :meta-fn (fn [mine _] mine)))
   ```"
  {:malli/schema [:=> [:cat Bucket Step (keyword-options PassOptions)] Bucket]}
  [bucket f & args]
  (monad/bind bucket f (opts/keyword-args "pass" args)))

(defn stir-in
  "Apply a plain function to the bucket's value (monadic fmap).

   A failed bucket skips `f` (with a :warning log of :kind :skip).
   If `f` throws, the exception is added to the bucket's :errors instead of
   escaping.

   Takes the bucket first, like `pass`, so steps chain with ->:

   ```clojure
   (-> (grab \"  Hello \")
       (stir-in clojure.string/trim)
       (stir-in clojure.string/upper-case))   ; => \"HELLO\"
   ```"
  {:malli/schema [:=> [:cat Bucket PureFn] Bucket]}
  [bucket f]
  (monad/fmap bucket f))

(defn consolidate
  "Flatten a Bucket whose value is a Bucket (monadic join).

   The inner bucket's value and errors are taken and its logs appended. If the
   value is not a Bucket, the result fails with an explanatory error.

   Options:
   - :meta-fn  combine outer and inner meta, called with both (default merge)"
  {:malli/schema [:=> [:cat Bucket (keyword-options ConsolidateOptions)] Bucket]}
  [bucket & args]
  (monad/join bucket (opts/keyword-args "consolidate" args)))

(defn step
  "Turn a plain function into a step: a function returning a Bucket, its
   value what f returned, its logs the lines f printed, its error the
   exception f threw. A Bucket f returns is joined, so a step stays a step.
   No tracing: wrap is a step, traced.

   ((step legacy/check-email) user)   ; => a bucket, like a function written for bucket
   (pass b (step legacy/check-email))

   It is monad.error/attempting on the Bucket monad, with f's output
   captured as logs. Composed with brigade, steps made this way compose as
   the plain functions do.

   Options:
   - :capture-stdout? true (default): record what f prints as log lines |
                      false: let it through to the terminal
   - :throw-if        a predicate on an exception f throws: truthy lets it
                      propagate, else it becomes the error (default: none,
                      every exception becomes the error). any? lets all
                      through
   - :record-fn       a recording function: what is kept of each printed
                      line (default bucket.record/standard; secrets are
                      redacted after it)
   - :fn-name         the name its log lines are recorded under (default:
                      from f, see bucket.util.format/fn-name)
   - :unwrap-secrets? false (default): marked arguments
                      (bucket.log.secret/mark) reach f still marked, so
                      nothing can leak | true: f gets their plain values, for
                      plain functions that use a secret. Either way the logs
                      show <redacted>: the text is hidden from every log and
                      error made while f runs (not from what f returns)"
  {:malli/schema [:=> [:cat AnyFn (keyword-options StepOptions)] BucketFn]}
  [f & args]
  (apply wrap/step f args))

(defn trace
  "The step `f` (a function returning a Bucket) with each call recorded in
   the Bucket it returns:

   --> name
       args: [...]
       ...            f's own logs, and traced calls made inside f, nested
       returning: ... (or nothing, when it failed)
   <-- name

   A step in, a step out: trace only adds those lines. Use it on a step
   written for bucket, or on a plain function made a step:
   (trace (step legacy/check-email)), which is what `wrap` does.

   Inside `fill`, its calls are recorded as a traced var's are: the -->
   line as the call starts (so fill's :stream-fn has it then), the rest as
   it returns.

   Options:
   - :record-fn  what is recorded of the arguments and the returned value
                 (default bucket.record/standard; secrets are redacted
                 after it)
   - :fn-name    the name in the --> and <-- lines (default: from f, see
                 bucket.util.format/fn-name)
   - :throw-if   a predicate on an exception (from f, or from recording its
                 value, say realizing a lazy result): truthy lets it
                 propagate, else it becomes the error (default: none, every
                 exception becomes the error). any? lets all through"
  {:malli/schema [:=> [:cat BucketFn (keyword-options TraceOptions)] BucketFn]}
  [f & args]
  (apply wrap/trace f args))

(defn bucketize
  "Lift a plain function of any number of arguments to take Buckets (or
   plain values, which are grabbed): the monad's liftM.

   ((bucketize f) b1 b2 ...) calls (f v1 v2 ...) and returns a Bucket that
   continues b1. If any argument failed, f is not called (a skip warning is
   logged). f may return a plain value or a Bucket, which is joined.
   Exceptions thrown by f become :errors, as with every bucket operation.

   That is all: what f prints goes to the terminal, and marked arguments
   reach it marked. To log the output and unwrap marked arguments, lift a
   step: (bucketize (step f)). `wrap` is (bucketize (trace (step f))).

   Options:
   - :meta-fn     combine the arguments' metas, called with them in order (default merge)
   - :grab-if     a predicate on each argument: those it accepts are grabbed,
                  the rest must be buckets (default (complement bucket?): grab
                  plain values; (constantly false) requires buckets,
                  (constantly true) hands f the buckets themselves)
   - :fn-name     the name shown in skip warnings (default: from f, see
                  bucket.util.format/fn-name)
   - :throw-if    a predicate on an exception f throws: truthy lets it
                  propagate, else it becomes the error (default: none,
                  every exception becomes the error, as with every bucket
                  operation). any? lets all through, as monad/lift does
   - :fail-fast?  false (default) | true: behave exactly like the plain
                  monad's lift (monad/lift): a new bucket carrying only the
                  first failed argument's errors, no skip warning, and f's
                  result as the value as it is. Can't be combined with :meta-fn"
  {:malli/schema [:=> [:cat AnyFn (keyword-options BucketizeOptions)] BucketFn]}
  [f & args]
  (let [{:keys [fn-name] :as options} (opts/keyword-args "bucketize" args)]
    (when (contains? options :fn-name) (options/check-fn-name! "bucketize" fn-name))
    (let [g (if fn-name
              (with-meta (fn [& args] (apply f args)) {:name fn-name})
              f)]
      (->> (dissoc options :fn-name)
           (merge {:grab-if (complement bucket?)})
           (monad/lift g)))))

(defn recover
  "Handle a failed bucket. If `bucket` has errors, (f errors) is called with
   its errors vector and must return a bucket that replaces the failure: a
   successful one clears the errors, a failed one replaces them. Logs are kept
   and an :info entry records what was recovered from. A bucket without errors
   is returned unchanged.

   Every error entry has a :kind: :reported (your code reported it),
   :thrown (an exception was caught), :invalid (a value failed `check`, or
   an exception marked :bucket.error/invalid true was caught) or :misuse (bucket was called wrongly,
   say a step returned a plain value). With :recover-if, `f` is only called
   when the predicate accepts every error; otherwise the bucket stays failed. Use
   it to recover from expected failures without hiding bugs.

   If `f` or the :recover-if predicate throws, or `f` returns a non-bucket, the
   original errors are kept and the new one is added.

   Options:
   - :meta-fn  combine the bucket's meta with the returned bucket's, called
               with both (default merge)
   - :recover-if  a predicate on each error entry, such as
                  bucket.error/reported?, thrown?, invalid? or misuse?; recover
                  only when it accepts every one (default (constantly true):
                  any error)

   Example:
   ```clojure
   (-> (fetch-user id)
       (recover (fn [errors] (grab guest-user)) :recover-if error/reported?)
       (pass greet))
   ```"
  {:malli/schema [:=> [:cat Bucket ErrorHandler (keyword-options RecoverOptions)] Bucket]}
  [bucket f & args]
  (monad/recover bucket f (opts/keyword-args "recover" args)))

(defn check
  "Check the bucket's value with the predicate `valid?`. A value it accepts
   leaves the bucket unchanged; any other fails the bucket (value nil) with
   one error entry of :kind :invalid, which bucket.error/invalid? tests for.
   A failed bucket skips the check. If `valid?` or :explain throws, the
   bucket fails with that exception instead.

   Any predicate works, a keyword too ((check b :email): the value has
   one); so do malli and clojure.spec: pass
   (m/validator Schema) or (partial s/valid? ::spec), with the matching
   explainer as :explain.

   Options:
   - :explain    a function of the value saying why it is invalid, such as
                 (m/explainer Schema) or (partial s/explain-data ::spec); its
                 result becomes the entry's :data (default: none)
   - :message    the entry's :message (default \"check failed: <name of valid?>\")
   A skipped check is logged as a :warning (:kind :skip).

   Example:
   ```clojure
   (-> (grab user)
       (check adult? :message \"must be 18 or older\")
       (pass save!))
   ```"
  {:malli/schema [:=> [:cat Bucket Predicate (keyword-options CheckOptions)] Bucket]}
  [bucket valid? & args]
  (monad/check bucket valid? (opts/keyword-args "check" args)))

(defn brigade
  "Line steps up into one step, like a bucket brigade: the bucket is passed
   from each step to the next. A step takes a plain value and returns a
   bucket; so does the brigade, so it can be called, passed, gathered over or
   put in another brigade.

   ```clojure
   (def checkout (brigade fetch-order price add-tax charge))

   (checkout 42)                          ; => Bucket
   (-> (grab 42) (pass checkout))         ; the same, from a bucket
   (gather-with checkout [41 42 43])
   (brigade checkout ship)                ; brigades nest
   ```

   ((brigade f g h) x) is (-> (f x) (pass g) (pass h)): logs accumulate, meta
   is merged (later steps win), and once a step fails the rest are skipped
   (each skip logged as a :warning). An exception or a
   non-bucket return from any step fails the bucket instead of escaping.
   Throws up front if a step isn't a function."
  {:malli/schema [:=> [:cat Step [:* Step]] Step]}
  [first-step & more-steps]
  (options/check-steps! "brigade" (cons first-step more-steps))
  (apply monad/>> first-step more-steps))

(defn gather
  "Combine buckets into a new Bucket whose :value is the vector of their values.

   Every input is looked at: by default the result carries all their errors
   (so it fails if any input failed), all their logs, and their merged meta.
   Each log and error entry records the id of its input under :bucket.

   Options:
   - :logs-fn  a function of the log vectors, in order (default bucket.log/combine:
               all of them, shared history once; bucket.log/chronological sorts by :time)
   - :meta-fn  a function of the metas, in order (default merge: later ones win)
   - :errors-fn  a function of the error vectors, in order (default concat: all of them)
   - :fail-fast?  false (default) | true: behave exactly like the plain
                  monad's sequence (monad/sequence-m): stop at the first
                  failed bucket, whose errors the result carries, with the
                  logs before it and a nil value. Can't be combined with
                  :logs-fn, :meta-fn or :errors-fn"
  {:malli/schema [:=> [:cat [:sequential Bucket] (keyword-options GatherOptions)] (bucket-of [:vector :any])]}
  [buckets & args]
  (monad/sequence-m buckets (opts/keyword-args "gather" args)))

(defn gather-with
  "Call a step (value -> Bucket) on each item and gather the results.

   Each call is protected like a `pass` step. Takes the same options as
   `gather`. With :fail-fast? true it behaves exactly like the plain monad's
   map-m (monad/map-m): the step isn't called on the items after the first
   failure."
  {:malli/schema [:=> [:cat Step seqable? (keyword-options GatherOptions)] (bucket-of [:vector :any])]}
  [f xs & args]
  (monad/map-m f xs (opts/keyword-args "gather-with" args)))

(defn grab
  "Grab a fresh Bucket, optionally with something in it (monadic pure).

   Forms:
   - (grab)                       empty bucket
   - (grab 42)                    bucket holding 42
   - (grab 42 :meta {...} ...)    value first, then options
   - (grab nil :errors [...])     options on a nil value

   The first argument is always the value, so (grab :meta) holds :meta.

   Options:
   - :logs   - vector of log entries (default [])
   - :errors - vector of errors (default []); each may be an exception, a
               message string, a map or nil, and any entry marks the bucket failed
   - :meta   - metadata map (default {})
   - :name   - name string; when omitted the bucket has no :name key

   Unknown options throw (\"grab: unknown option :nmae (did you mean :name?)\"),
   and so do options that don't come in pairs (a single map after the value
   included: write (grab nil :meta {...})) and a :value option."
  {:malli/schema [:=> [:cat [:? [:cat :any (keyword-options GrabOptions)]]] Bucket]}
  [& args]
  (apply monad/pure args))

(defn print
  "Print the whole bucket (logs, errors, meta, value) with secrets redacted.

   Options:
   - :out        :both (default) | :stdout | :file | :none
   - :dir        directory for the file (default out/<bucket-name>, or
                 ./bucket for an unnamed bucket)
   - :name       base file name (default the bucket's :name, else its :id);
                 the file is <name>-bucket.edn
   - :timestamp? prefix the file name with a timestamp (default true)

   Unknown options throw."
  {:malli/schema [:=> [:cat Bucket (keyword-options PrintOptions)] :nil]}
  [bucket & args]
  (let [options (opts/keyword-args "bucket/print" args)]
    (output/check-options! "bucket/print" #{} options)
    (output/print-part! (print/text bucket) options
                        {:header "=== Bucket ===" :announce "Bucket written to"
                         :bucket-name (:name bucket) :default-dir "bucket"
                         :base (output/part-name bucket (:name options) "bucket")
                         :type "bucket" :ext "edn"})
    nil))

(defn trace!
  "Funnel vars so their calls are recorded inside `fill`. Each target is
   a var (#'my.app/f) or a namespace (symbol or object) meaning all its
   functions. Functions keep their behaviour; outside `fill` they just call
   the original. Already-traced vars are left alone. Returns the vars
   newly traced.

   A var that can't be traced (a macro, a multimethod, a protocol method,
   not a function, or in bucket's own namespaces or clojure.*) throws when
   named directly and is skipped when part of a namespace."
  {:malli/schema [:=> [:cat [:* TraceTarget]] [:vector Var]]}
  [& targets]
  (apply wrap/trace! targets))

(defn untrace!
  "Restore the original functions of `targets` (vars or namespaces), or of
   every traced var when called without arguments. Returns the vars
   restored."
  {:malli/schema [:=> [:cat [:* TraceTarget]] [:vector Var]]}
  [& targets]
  (apply wrap/untrace! targets))

(defn fill
  "Fill a bucket by calling `f` with `args`: its value, or its error if an
   exception escapes it, with everything it printed and every call it made
   to a traced function (see `trace!`) as logs.

   ```clojure
   (fill legacy/checkout cart)                  ; => Bucket
   (fill {:name \"nightly\"} legacy/checkout cart)
   (fill (fn [] (load-cart) (legacy/checkout cart)))   ; a block of code
   (partial fill legacy/checkout)               ; a step: value -> Bucket
   ```

   Pass the function and its arguments, not the result of calling it: in
   (fill (legacy/checkout cart)) the call has already run, unrecorded, by
   the time fill sees it, so that throws.

   Each traced call is recorded as wrap records its calls (see
   bucket.wrap.entries): --> / <-- entries, args:, printed lines and
   returning:, as data with secrets redacted, kept as the recording function
   keeps them (bucket.record). What is printed of them is up
   to the log function of spill and bucket.log/print (bucket.log/standard
   by default).

   `opts` (optional, first, so `args` can come last):
   - :capture-stdout? record printed output as log lines; false lets it through
                      (default true)
   - :throw-if        a predicate on an exception escaping f: truthy lets
                      it propagate, else it becomes the error (default:
                      none, every exception becomes the error); any? lets
                      all through
   - :record-fn       what is recorded of each argument list, printed line
                      and returned value (default (bucket.record/standard))
   - :name, :meta    for the resulting bucket"
  {:malli/schema [:=> [:cat [:? [:maybe FillOptions]] AnyFn [:* :any]] Bucket]}
  [& arguments]
  (apply wrap/fill arguments))

(defn with-tracing
  "Funnel `targets` (vars or namespaces, see `trace!`), call `thunk`
   (a function of no arguments), then restore those that weren't traced
   before. Returns what thunk returns. Usually combined with `fill`:

   (with-tracing [#'total #'report]
     (fn [] (fill (fn [] (report [1 2 3])))))"
  {:malli/schema [:=> [:cat [:sequential TraceTarget] Thunk] :any]}
  [targets thunk]
  (wrap/with-tracing targets thunk))
