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
   - recover     - replace a failure with the bucket a handler returns (catchError)
   - check       - fail the bucket when its value doesn't pass a predicate
   - fail, failed?, bucket?

   The monad names refer to bucket.core.monad, which builds these on the
   plain monad in `monad`.

   Failures never escape as exceptions from these helpers: they become :errors.
   Misuse that can be detected up front (unknown options, invalid strategies,
   non-bucket arguments) throws immediately.

   Output helpers live in bucket.spouts (spill, pour-in, drain-*), logging in
   bucket.log, calling plain functions with tracing in bucket.wrap. `print`
   and the tracing helpers (`funnel!`, `fill`) are also here."
  (:refer-clojure :exclude [print])
  (:require [util.format :as format]
            [util.opts :as opts]
            [util.output :as output]
            [bucket.core.step :as step]
            [bucket.core.type :as type]
            [bucket.log.secret :as secret]
            [bucket.wrap :as wrap]
            [bucket.spouts.print :as print]
            [bucket.wrap.trace :as trace]
            [bucket.core.monad :as monad]
            [schemas.bucket :as bs]))

(defn bucket?
  "True when `x` is a Bucket: a map carrying :id, :logs and :errors."
  [x]
  (type/bucket? x))

(defn failed?
  "True when the bucket has errors (its :errors vector is non-empty)."
  [bucket]
  (type/failed? bucket))

(defn fail
  "Return `bucket` failed with the given errors appended and :value nil.
   Each error may be an exception, a message string, a map, or nil."
  [bucket & errors]
  (apply type/fail bucket errors))

(defn pass
  "Pass the bucket's value to the next step (monadic bind).

   `f` takes the value and must return a Bucket. Its value and errors are taken,
   its logs appended. A failed bucket skips the step. If `f` throws, or returns
   something that is not a bucket, the result fails with an explanatory error.

   Options:
   - :meta        combine this bucket's meta with the step's:
                  :merge (default) | :take-first | :take-last | [:take-if pred] | (fn [metas] ...)
   - :on-failure  when the bucket already failed:
                  :skip (default) don't call f
                  :continue call f on the current value anyway, keeping the errors
                  [:continue-if pred] continue when (pred errors) is truthy
   - :log-skip?   log a :warning when the step is skipped (default true; see
                  bucket.core.step/*log-skips?* to turn it off everywhere)

   Schema:
   ```clojure
   [:=> [:cat Bucket BucketFunction [:* :any]] Bucket]
   ```

   Example:
   ```clojure
   (-> (grab 5)
       (pass (fn [x] (grab (* x 2))))
       (pass (fn [x] (grab (inc x) :meta {:step 2})) :meta :take-first))
   ```"
  {:malli/schema [:=> [:cat bs/Bucket bs/BucketFunction [:* :any]] bs/Bucket]}
  [bucket f & args]
  (monad/bind bucket f (opts/keyword-args "pass" args)))

(defn stir-in
  "Apply a plain function to the bucket's value (monadic fmap).

   A failed bucket skips `f` (with a :warning log, see bucket.core.step/*log-skips?*).
   If `f` throws, the exception is added to the bucket's :errors instead of
   escaping.

   Takes the bucket first, like `pass`, so steps chain with ->:

   ```clojure
   (-> (grab \"  Hello \")
       (stir-in clojure.string/trim)
       (stir-in clojure.string/upper-case))   ; => \"HELLO\"
   ```

   Schema:
   ```clojure
   [:=> [:cat Bucket PureFunction] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket bs/PureFunction] bs/Bucket]}
  [bucket f]
  (monad/fmap bucket f))

(defn consolidate
  "Flatten a Bucket whose value is a Bucket (monadic join).

   The inner bucket's value and errors are taken and its logs appended. If the
   value is not a Bucket, the result fails with an explanatory error.

   Options:
   - :meta  combine outer and inner meta (default :merge)

   Schema:
   ```clojure
   [:=> [:cat Bucket [:* :any]] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket [:* :any]] bs/Bucket]}
  [bucket & args]
  (monad/join bucket (opts/keyword-args "consolidate" args)))

(defn- revealing
  "`f` taking marked arguments unwrapped. Exceptions are caught while the
   secrets are still known, so they are hidden in the error entry."
  [f fname]
  (with-meta
    (fn [& args]
      (let [[plain revealed] (secret/reveal-all (vec args))]
        (if (empty? revealed)
          (apply f args)
          (secret/with-revealed revealed
                                (fn []
                                  (type/try-catching type/caught-failure
                                                     (fn [] (apply f plain))))))))
    {:name fname}))

(defn bucketize
  "Turn a plain function of any number of arguments into one that takes Buckets
   (or plain values, which are grabbed).

   ((bucketize f) b1 b2 ...) calls (f v1 v2 ...) and returns a Bucket that
   continues b1. If any argument failed, f is not called. Exceptions thrown by
   f become :errors. f may return a plain value or a Bucket.

   This is `bucket.wrap/wrap` without tracing, argument logging or stdout
   capture. grab, by contrast, turns a *value* into a Bucket.

   Marked arguments (bucket.log.secret/mark) are passed to f unwrapped, as in
   `wrap`, and hidden from logs and errors made while f runs.

   Options:
   - :meta        combine the arguments' meta (default :merge)
   - :log-skip?   log a :warning when f is skipped (default true)
   - :grab-args   :auto (default) grab each argument that isn't a bucket |
                  :never arguments must be buckets | :always grab every one
   - :unmark-args :auto (default) pass marked arguments unwrapped |
                  :never pass them marked
   - :fn-name     the name shown in skip warnings (default: from f, see
                  util.format/fn-name)
   - :fail-fast?  false (default) | true: behave exactly like the plain
                  monad's lift (monad/lift): a new bucket carrying only the
                  first failed argument's errors, no skip warning, and f's
                  result as the value as it is. Can't be combined with :meta
                  or :log-skip?

   Schema:
   ```clojure
   [:=> [:cat PureFunction [:* :any]] ifn?]
   ```"
  {:malli/schema [:=> [:cat ifn? [:* :any]] ifn?]}
  [f & args]
  (let [{:keys [unmark-args fn-name] :or {unmark-args :auto} :as options} (opts/keyword-args "bucketize" args)]
    (opts/check-choice! "bucketize" :unmark-args [:auto :never] unmark-args)
    (when (contains? options :fn-name) (wrap/check-fn-name! "bucketize" fn-name))
    (let [fname (or fn-name (format/fn-name f))
          g (cond
              (not= :never unmark-args) (revealing f fname)
              fn-name (with-meta (fn [& args] (apply f args)) {:name fname})
              :else f)]
      (->> (dissoc options :unmark-args :fn-name)
           (merge {:grab-args :auto})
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
   say a step returned a plain value). With :when, `f` is only called when
   the predicate accepts every error; otherwise the bucket stays failed. Use
   it to recover from expected failures without hiding bugs.

   If `f` or the :when predicate throws, or `f` returns a non-bucket, the
   original errors are kept and the new one is added.

   Options:
   - :meta  combine the bucket's meta with the returned bucket's (default :merge)
   - :when  a predicate on one error entry (default: recover from any error),
            such as bucket.error/reported?, thrown?, invalid? or misuse?

   Example:
   ```clojure
   (-> (fetch-user id)
       (recover (fn [errors] (grab guest-user)) :when error/reported?)
       (pass greet))
   ```"
  {:malli/schema [:=> [:cat bs/Bucket ifn? [:* :any]] bs/Bucket]}
  [bucket f & args]
  (monad/recover bucket f (opts/keyword-args "recover" args)))

(defn check
  "Check the bucket's value with the predicate `valid?`. A value it accepts
   leaves the bucket unchanged; any other fails the bucket (value nil) with
   one error entry of :kind :invalid, which bucket.error/invalid? tests for.
   A failed bucket skips the check. If `valid?` or :explain throws, the
   bucket fails with that exception instead.

   Any predicate works, so do malli and clojure.spec: pass
   (m/validator Schema) or (partial s/valid? ::spec), with the matching
   explainer as :explain.

   Options:
   - :explain    a function of the value saying why it is invalid, such as
                 (m/explainer Schema) or (partial s/explain-data ::spec); its
                 result becomes the entry's :data (default: none)
   - :message    the entry's :message (default \"check failed: <name of valid?>\")
   - :log-skip?  log a :warning when the check is skipped (default true; see
                 bucket.core.step/*log-skips?*)

   Example:
   ```clojure
   (-> (grab user)
       (check adult? :message \"must be 18 or older\")
       (pass save!))
   ```

   Schema:
   ```clojure
   [:=> [:cat Bucket ifn? [:* :any]] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket ifn? [:* :any]] bs/Bucket]}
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
   (each skip logged, see bucket.core.step/*log-skips?*). An exception or a
   non-bucket return from any step fails the bucket instead of escaping.
   Throws up front if a step isn't a function.

   Schema:
   ```clojure
   [:=> [:cat BucketFunction [:* BucketFunction]] BucketFunction]
   ```"
  {:malli/schema [:=> [:cat bs/BucketFunction [:* bs/BucketFunction]] bs/BucketFunction]}
  [first-step & more-steps]
  (step/check-steps! "brigade" (cons first-step more-steps))
  (apply monad/>> first-step more-steps))

(defn gather
  "Combine buckets into a new Bucket whose :value is the vector of their values.

   Every input is looked at: by default the result carries all their errors
   (so it fails if any input failed), all their logs, and their merged meta.
   Each log and error entry records the id of its input under :bucket.

   Options:
   - :logs    :concat (default) | :chronological | :take-first | :take-last | :drop | [:keep-if pred] | fn
   - :meta    :merge (default) | :take-first | :take-last | [:take-if pred] | fn
   - :errors  :collect (default) | :take-first | fn
   - :fail-fast?  false (default) | true: behave exactly like the plain
                  monad's sequence (monad/sequence-m): stop at the first
                  failed bucket, whose errors the result carries, with the
                  logs before it and a nil value. Can't be combined with
                  :logs, :meta or :errors

   Schema:
   ```clojure
   [:=> [:cat BucketSequence [:* :any]] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/BucketSequence [:* :any]] bs/Bucket]}
  [buckets & args]
  (monad/sequence-m buckets (opts/keyword-args "gather" args)))

(defn gather-with
  "Call a step (value -> Bucket) on each item and gather the results.

   Each call is protected like a `pass` step. Takes the same options as
   `gather`. With :fail-fast? true it behaves exactly like the plain monad's
   map-m (monad/map-m): the step isn't called on the items after the first
   failure.

   Schema:
   ```clojure
   [:=> [:cat BucketFunction [:sequential :any] [:* :any]] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/BucketFunction [:sequential :any] [:* :any]] bs/Bucket]}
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
   included: write (grab nil :meta {...})) and a :value option.

   Schema:
   ```clojure
   [:=> [:cat [:? :any] [:* [:cat :keyword :any]]] Bucket]
   ```"
  {:malli/schema [:=> [:cat [:? :any] [:* [:cat :keyword :any]]] bs/Bucket]}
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
  [bucket & args]
  (let [{:keys [out] :or {out :both} :as options} (opts/keyword-args "bucket/print" args)]
    (output/check-options! "bucket/print" #{} options)
    (output/emit! out
                  (fn [] (print/->stdout bucket))
                  (fn [] (apply print/->file bucket (output/file-args options))))))

;;; tracing existing code (see bucket.wrap.trace)

(defn funnel!
  "Funnel vars or whole namespaces so their calls are recorded inside
   `fill`, without changing what they take, return or throw. See
   `bucket.wrap.trace/funnel!`."
  [& targets]
  (apply trace/funnel! targets))

(defn unfunnel!
  "Undo `funnel!` for `targets`, or for everything when called without
   arguments. See `bucket.wrap.trace/unfunnel!`."
  [& targets]
  (apply trace/unfunnel! targets))

(defn fill
  "Fill a bucket by calling `f` with `args`: its value (or error), what it
   printed, and every funneled call it made. An options map may come first.

   ```clojure
   (fill legacy/checkout cart)
   (fill {:name \"nightly\"} legacy/checkout cart)
   (fill (fn [] ...))                ; a block of code
   (partial fill legacy/checkout)    ; a step, for pass, brigade, gather-with
   ```

   See `bucket.wrap.trace/fill`."
  [& arguments]
  (apply trace/fill arguments))

(defn with-funnels
  "Funnel `targets` while calling `thunk`, then undo it. See
   `bucket.wrap.trace/with-funnels`."
  [targets thunk]
  (trace/with-funnels targets thunk))
