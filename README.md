# 🪣 Bucket

A useful, beginner-friendly monad.

Instead of talking about monads, functors, and applicatives, we talk about **buckets**. You **grab** a bucket, **pass** it around, **stir** things into it, and eventually **spill** out the results.

## Why Bucket?

Traditional monad libraries can be intimidating with their academic terminology. Bucket makes functional programming patterns accessible by using intuitive, everyday metaphors:

- ✅ **Automatic error handling** - errors short-circuit the computation chain
- ✅ **Log accumulation** - track what happened at each step
- ✅ **Metadata support** - attach context to your computations
- ✅ **Composable operations** - chain transformations naturally
- ✅ **Beginner-friendly API** - no PhD required

## Quick Start

```clojure
(require '[bucket :as bucket])

;; Grab a fresh bucket with a value
(def my-bucket (bucket/grab 42))

;; Pass the value through a series of steps
(-> (bucket/grab 5)
    (bucket/pass (fn [x] (bucket/grab (* x 2))))  ; 10
    (bucket/pass (fn [x] (bucket/grab (+ x 3))))  ; 13
    (bucket/stir-in inc))                         ; 14

;; Errors short-circuit: later steps are skipped (and the skip is logged)
(-> (bucket/grab 5)
    (bucket/pass (fn [_] (bucket/grab nil :errors ["Oops!"])))
    (bucket/pass (fn [x] (bucket/grab (* x 2))))) ; never runs
;; => Bucket with :errors [{:message "Oops!"}]

;; ...until you recover
(-> (bucket/grab nil :errors ["Oops!"])
    (bucket/recover (fn [errors] (bucket/grab 0)))
    (bucket/pass (fn [x] (bucket/grab (inc x))))) ; => 1

;; Spill the bucket to get the result
(require '[bucket.spouts :as spouts])
(spouts/spill my-bucket)
```

## Core Concepts

### The Bucket Structure

A Bucket is a map:

```clojure
{:id "01HMXYZ..."       ; unique ULID, always present
 :name "order-7"        ; only present when you give one
 :meta {}               ; metadata map
 :value 42              ; your value (anything)
 :logs []               ; vector of log entries
 :errors []}            ; vector of error entries; non-empty means failed
```

**Errors.** A bucket has failed when `:errors` is non-empty, whatever the
entries contain. Each entry is normalized to a map:

| You pass | Entry |
|---|---|
| an exception `e` | `{:exception e :message (ex-message e)}` |
| a string | `{:message "..."}` |
| a map | kept as is |
| `nil` | `{}`: an error with no details is still an error |

Stack traces are rendered from `:exception` when printing; they're never stored.

**Where entries came from.** When buckets are combined (`gather`, `wrap` with
several arguments), log and error entries record their origin under `:bucket`,
the id of the bucket they came from. An entry without `:bucket` belongs to the
bucket holding it.

**Nothing throws at runtime.** Exceptions inside steps, a step that returns
something other than a bucket, or consolidating a non-bucket all become
`:errors`. That includes `AssertionError` (failed `:pre`/`:post` and `assert`)
and `StackOverflowError`. Only errors that mean the JVM or the program itself is
broken are rethrown: `OutOfMemoryError` and other `VirtualMachineError`s, and
`LinkageError`s such as `NoClassDefFoundError`. An `InterruptedException` is
recorded as an error and the thread's interrupt flag is set again, so
cancellation (`future-cancel`, executor shutdown) still works. Mistakes that can be caught up front throw immediately: an unknown
option (`:nmae`), an invalid strategy, or a non-bucket where a bucket is
required.

### Core Operations

#### `grab` - Creating Buckets

```clojure
(bucket/grab)                                ; empty bucket
(bucket/grab 42)                             ; holding 42
(bucket/grab 42 :name "answer" :meta {:source :api})
(bucket/grab {:order 7} :logs (log/log [] "received"))
(bucket/grab nil :errors [(ex-info "db down" {}) "while loading order 7"])

(bucket/grab "data" :nmae "x")
;; throws: grab: unknown option :nmae (:nmae -> did you mean :name?).
;;         Allowed: :errors, :logs, :meta, :name
```

The first argument is always the value and options follow it in pairs, so
`(bucket/grab :meta)` holds `:meta`. To set options on a nil value, write the
nil: `(bucket/grab nil :errors [...])`. A single map after the value, as in
`(bucket/grab :meta {:a 1})`, throws and says so.

#### `pass` - Chaining Steps

A step takes the value and returns a bucket. Its value and errors are taken and
its logs appended; the result keeps the original bucket's `:id` and `:name`.

```clojure
(-> (bucket/grab 10)
    (bucket/pass (fn [x] (bucket/grab (+ x 5))))
    (bucket/pass (fn [x] (bucket/grab (* x 2)))))

;; a step that forgets to grab fails gracefully
(bucket/pass (bucket/grab 5) (fn [x] (* x 2)))
;; => :errors [{:message "pass: the step must return a bucket (use grab), but it returned java.lang.Long"}]
```

#### `brigade` - Lining Steps Up

Like a bucket brigade passing a bucket hand to hand, `brigade` lines steps up
into one new step. It runs nothing yet: call it later with a value, or use it
anywhere a step goes.

```clojure
(def checkout (bucket/brigade fetch-order price add-tax charge))

(checkout 42)                                  ; => Bucket
(-> (bucket/grab 42) (bucket/pass checkout))   ; the same, from a bucket you have
(bucket/gather-with checkout [41 42 43])       ; over many inputs
(bucket/brigade checkout ship)                 ; brigades nest
```

`((brigade f g h) x)` is `(-> (f x) (pass g) (pass h))`: logs accumulate, meta
is merged, and once a step fails the rest are skipped (each skip logged).

#### Combining meta

`pass`, `consolidate`, `gather`, `gather-with`, `bucketize` and `wrap` all take
a `:meta` option saying how the meta of the buckets involved is combined:

| `:meta` | Result |
|---|---|
| `:merge` (default) | all merged, later buckets win on conflicting keys |
| `:take-first` | the first bucket's meta (for `pass`: the incoming bucket) |
| `:take-last` | the last bucket's meta (for `pass`: the step's) |
| `[:take-if pred]` | the first meta satisfying `pred` |
| `(fn [metas] ...)` | whatever the function returns |

```clojure
(bucket/pass b step :meta :take-first)
(bucket/gather bs :meta [:take-if :trace-id])
```

#### Handling failures

Once a bucket has errors, later `pass`, `stir-in`, `wrap` and `bucketize` steps
are **skipped**, and each skip leaves a `:warning` log entry such as
`skipped pass my.app/enrich: the bucket has 1 error`, so the logs show which
steps never ran. Turn it off per call with `:log-skip? false`, or everywhere:

```clojure
(binding [bucket.core.step/*log-skips?* false] ...)
(alter-var-root #'bucket.core.step/*log-skips?* (constantly false))
```

`pass` decides what to do with a failed bucket through `:on-failure`:

| `:on-failure` | When the bucket already failed |
|---|---|
| `:skip` (default) | don't call the step |
| `:continue` | call the step anyway on the current value; the existing errors are kept and the step's errors are added |
| `[:continue-if pred]` | continue when `(pred errors)` is truthy, otherwise skip |

```clojure
;; treat recoverable errors as warnings: keep them, but keep going
(bucket/pass b step :on-failure [:continue-if (fn [x] (every? :recoverable? x))])
```

`recover` handles a failure. `(f errors)` gets the errors vector and returns a
bucket that replaces the failure: a successful bucket clears the errors (an
`:info` log entry records what was recovered from), a failed one replaces them.
A bucket without errors is passed through untouched. If `f` throws, the
original errors are kept and the new one added.

```clojure
(-> (fetch-user id)
    (bucket/recover (fn [errors]
                      (if (some (fn [x] (= 404 (:status x))) errors)
                        (bucket/grab guest-user)
                        (bucket/grab nil :errors errors))))   ; re-fail with the same errors
    (bucket/pass greet))
```

#### `stir-in` - Transforming Values

```clojure
(-> (bucket/grab "hello")
    (bucket/stir-in clojure.string/upper-case)
    (bucket/stir-in (fn [x] (str x "!"))))
;; => Bucket with :value "HELLO!"

;; an exception becomes an error, and later steps are skipped
(-> (bucket/grab "abc") (bucket/stir-in parse-long) (bucket/stir-in inc))
;; => :errors [{:exception #error{...NullPointerException...} :message "..."}]
```

#### `gather` - Combining Buckets

`gather` makes a new bucket whose value is the vector of the inputs' values. It
looks at every input: by default it collects all their errors, all their logs
(tagged with their origin) and merges their meta.

```clojure
(bucket/gather [(bucket/grab 1 :meta {:a 1})
                (bucket/grab 2 :meta {:b 2})])
;; => :value [1 2], :meta {:a 1 :b 2}

(bucket/gather [(bucket/grab 1)
                (bucket/grab nil :errors ["two failed"])
                (bucket/grab nil :errors ["three failed"])])
;; => failed, with both errors, each recording which bucket it came from
```

| Option | Choices |
|---|---|
| `:logs` | `:concat` (default; every bucket's full logs in bucket order, history shared by derived buckets included once), `:chronological`, `:take-first`, `:take-last`, `:drop`, `[:keep-if pred]` (only entries matching `pred`), or `(fn [log-vectors] ...)` |
| `:meta` | see "Combining meta" |
| `:errors` | `:collect` (default), `:take-first`, or `(fn [error-vectors] ...)` |

#### `gather-with` - Map and Gather

```clojure
(bucket/gather-with (fn [x] (bucket/grab (* x 2))) [1 2 3 4 5])
;; => :value [2 4 6 8 10]
```

Each call is protected like a `pass` step, and the options are the same as `gather`'s.

#### `consolidate` - Flattening Nested Buckets

```clojure
(bucket/consolidate (bucket/grab (bucket/grab 5)))   ; => :value 5, logs of both

(bucket/consolidate (bucket/grab {:a 1}))
;; => :errors [{:message "consolidate: the value must be a bucket, but it is clojure.lang.PersistentArrayMap"}]
```

`pass` is `stir-in` followed by `consolidate`, so both report a non-bucket the
same way.

#### `bucketize` vs `grab` vs `wrap`

- `grab` turns a **value** into a bucket.
- `bucketize` turns a **function** of N values into a function of N buckets
  (plain values are grabbed). The result continues the first bucket,
  short-circuits on failed arguments, and turns exceptions into errors.
- `wrap` is `bucketize` plus tracing (`-->`/`<--`), argument and return
  logging, and stdout capture.

```clojure
(def add (bucket/bucketize +))
(add (bucket/grab 1) 2)   ; => :value 3

(wrap / 10 4)             ; => :value 5/2, traced
```

Both take `:grab-args`, which says how arguments become buckets:

| `:grab-args` | Arguments |
|---|---|
| `:auto` (default) | each one that isn't a bucket is grabbed; buckets pass through |
| `:never` | must be buckets; anything else throws (catches a value passed by mistake) |
| `:always` | every one is grabbed, buckets too, so a bucket reaches the function as a value |

A plain map that happens to have `:id`, `:logs` and `:errors` keys counts as a
bucket under `:auto`.

### Spouts - Getting Data Out

Spouts are utilities for extracting data from buckets or combining them.

#### `spill` - The Main Output Function

Spill your bucket to get the result: by default it prints the value, the logs
and any errors, to stdout and to files, and returns the value.

```clojure
(require '[bucket.spouts :as spouts])

;; Basic usage - returns the result
(spouts/spill my-bucket)

;; :out sends the value, logs and errors to one place
(spouts/spill my-bucket :out :stdout)      ; Print to console
(spouts/spill my-bucket :out :file)        ; Write to files
(spouts/spill my-bucket :out :none)        ; Silent

;; Each part can still be set on its own, and that wins over :out
(spouts/spill my-bucket :log-out :stdout)              ; Logs to console, rest to both
(spouts/spill my-bucket :out :file :error-out :both)   ; All to file, errors also printed

;; The other parts are off unless you ask for them
(spouts/spill my-bucket :meta-out :both :id-out :stdout :name-out :stdout)
(spouts/spill my-bucket :bucket-out :file)             ; the whole bucket, as .edn

;; Require a non-nil result
(spouts/spill my-bucket :require-value true)  ; Fails if result is nil

;; Custom output directory and file names (same options as the print functions)
(spouts/spill my-bucket :dir "my-logs")
(spouts/spill my-bucket :dir "my-logs" :name "nightly" :timestamp? false)
;; => my-logs/nightly.log, my-logs/nightly-value.edn
```

| Option | Prints | Default |
|---|---|---|
| `:value-out` | the value | `:out` (`:both`) |
| `:log-out` | the logs | `:out` (`:both`) |
| `:error-out` | the errors, when there are any | `:out` (`:both`) |
| `:meta-out` | the meta | `:none` |
| `:id-out` | the id | `:none` |
| `:name-out` | the name | `:none` |
| `:bucket-out` | the whole bucket | `:none` |

Each takes `:none`, `:stdout`, `:file` or `:both`. `:out` only sets the first
three. Parts print in the order id, name, logs, meta, errors, value, whole
bucket.

#### `drain-*` - Extracting Specific Fields

```clojure
(spouts/drain-value my-bucket)    ; Get just the value
(spouts/drain-logs my-bucket)     ; Get just the logs
(spouts/drain-errors my-bucket)   ; Get just the errors
(spouts/drain-id my-bucket)       ; Get the ID
(spouts/drain-name my-bucket)     ; Get the name (nil when unnamed)
(spouts/drain-meta my-bucket)     ; Get the metadata
```

#### `pour-in` - Combining Buckets

Fill one bucket with another. The first argument is the bucket being filled, so
in a chain the threaded bucket is the one that continues (its `:id` and
`:name`); entries poured in from the other bucket record its id under `:bucket`.

```clojure
(spouts/pour-in to-bucket from-bucket & options)

(-> order (spouts/pour-in shipping))   ; the order, with the shipping details poured in
```

By default (`:type :auto`) the values combine according to their types:

| from-value | to-value | result |
|---|---|---|
| function | anything | `(from-value to-value)` |
| map | map | merged, to-value wins |
| sequential | sequential | from's items, then to's |
| set | set | union |
| `nil` | anything | the other value (and vice versa) |
| anything else | | `[from-value to-value]` |

```clojure
(spouts/pour-in (bucket/grab 41) (bucket/grab inc))                 ; => 42
(spouts/pour-in (bucket/grab {:b 2}) (bucket/grab {:a 1 :b 0}))     ; => {:a 1 :b 2}
(spouts/pour-in (bucket/grab 2) (bucket/grab 1))                    ; => [1 2]
(spouts/pour-in (bucket/grab 2) (bucket/grab 1) :type :drop)        ; => 2
```

| Option | Choices |
|---|---|
| `:type` | `:auto` (default), `:stir-in`, `:gather`, `:drop`, or `(fn [from-value to-value] ...)` |
| `:logs` | same as `gather`: `:concat` (default, from's then to's), `:chronological`, `:take-first`, `:take-last`, `:drop`, `[:keep-if pred]`, or a function |
| `:errors` | `:collect` (default, both buckets' errors), `:take-first`, or a function |
| `:meta` | `:merge` (default, to's meta wins), `:take-first`, `:take-last`, `[:take-if pred]`, a function, or `:snapshot` (from's meta kept under `:previous-buckets`) |
| `:name` | a name for the result (default the to-bucket's name) |

If either bucket failed, the values aren't combined and `:value` is `nil`. An
exception while combining becomes an error.

Teach `:auto` about your own types by extending the `bucket.spouts.pour/Pour` protocol:

```clojure
(extend-protocol bucket.spouts.pour/Pour
  my.app.Money
  (pour-value [from to] (money+ from to)))
```

#### `serialize-bucket` - Serialization

Save bucket state to JSON or EDN. Exceptions are written as plain maps (class,
message, data, stack trace), so an EDN dump can be read back; secrets are
redacted.

```clojure
(require '[bucket.spouts.reserve :as reserve])

;; As EDN, to stdout and a file (./<timestamp>-bucket.edn)
(reserve/serialize-bucket my-bucket)

;; To stdout only
(reserve/serialize-bucket my-bucket :out :stdout)

;; To file as JSON
(reserve/serialize-bucket my-bucket
  :format :json
  :out :file
  :dir "output"
  :name "my-bucket")
```

#### `summarize` - Quick Overview

```clojure
(reserve/summarize my-bucket)
;; => {:id "01HMXYZ...", :meta {}, :log-count 3, :error-count 0, :value-type :number}
;;    (:name is included when the bucket has one)
```

#### `log-metrics`, `collect-logs`, `collect-errors`

```clojure
(reserve/log-metrics my-bucket)
;; => {:total-logs 3, :log-levels {:info 2, :warning 1},
;;     :first-timestamp 1733.., :last-timestamp 1733.., :time-span 12}

;; every entry from several buckets, tagged with the id of its bucket
(reserve/collect-logs [order shipping])
(reserve/collect-errors [order shipping])
```

### Logging

The primary way to add logs to a bucket is with the `log` function, which appends log entries to a log vector:

```clojure
(require '[bucket.log :as log])

;; Start with an empty log vector
(def logs [])

;; Add a basic log entry (defaults to :info level)
(def logs (log/log logs "Processing started"))

;; Add logs with different levels
(def logs (-> logs
              (log/log "Debug information" :level :debug)
              (log/log "Important info" :level :info)
              (log/log "Be careful!" :level :warning)
              (log/log "Something failed" :level :error)
              (log/log "System down!" :level :critical)))

;; Add indented logs
(def logs (-> logs
              (log/log "Main step")
              (log/log "Sub-step 1" :indent 2)
              (log/log "Sub-step 2" :indent 2)))

;; Indent automatically inherits from previous entry
(def logs (-> logs
              (log/log "Parent operation" :indent 1)
              (log/log "Child operation")))  ; Automatically indented at level 1

;; Redact sensitive information (warning: not foolproof)
(def logs (log/log logs
                   "password=secret123"
                   :check-secrets? true))
;; => Logs "* log redacted *" instead of the actual message
```

#### Using logs with buckets

Logs are typically added when creating buckets:

```clojure
(require '[bucket :as b])

;; Create a bucket with logs
(def my-bucket
  (b/grab {:status "ok"}
    :logs (-> []
              (log/log "Started processing")
              (log/log "Validated input" :indent 2)
              (log/log "Processing complete"))))

;; Add logs when passing buckets
(b/pass my-bucket
  (fn [data]
    (b/grab (assoc data :processed true)
      :logs (log/log [] "Data processed" :level :info))))

;; log and the level helpers also append straight to a bucket
(-> (b/grab 42)
    (log/info "Loaded the answer")
    (log/warning "It is a little large" :indent 2))
```

The message always comes second, and options follow it in pairs. Unknown
options throw.

#### Filtering logs

`log/filter` keeps the entries that meet every criterion. Each criterion is a
`[comparison target]` pair:

```clojure
(log/filter my-bucket :level [:gte :warning])                       ; warnings and worse
(log/filter logs :level [:gte :info] :value [:neq #"heartbeat"])    ; both must hold
(log/filter logs :indent [:lte 2])                                  ; top-level steps only
(log/filter logs :time [:gte cutoff])                               ; an Instant or epoch millis
```

| Criterion | Comparisons | Target |
|---|---|---|
| `:level` | `:lte`, `:gte`, `:eq` | `:debug` < `:info` < `:warning` < `:error` < `:critical` |
| `:indent` | `:lte`, `:gte`, `:eq` | a number |
| `:time` | `:lte`, `:gte`, `:eq` | an `Instant` or epoch millis |
| `:value` | `:eq` (matches), `:neq` (doesn't) | a regex, or a string turned into one |

#### Automatic password detection

When `:check-secrets? true` is enabled, the `log` function automatically redacts messages that appear to contain sensitive information like passwords, API keys, tokens, and other secrets.

### Wrapping - Calling Plain Functions on Buckets

`wrap` calls an ordinary function on plain values or buckets, and returns a
bucket. Along the way it traces the call, logs the arguments and the return
value (redacting secrets), captures anything printed, and turns exceptions into
errors.

```clojure
(require '[bucket.wrap :refer [wrap]])

(defn add [x y] (+ x y))

(wrap add 1 2)                     ; plain values are grabbed
(wrap add (bucket/grab 1) 2)       ; buckets and values mix
;; => Bucket with :value 3 and logs:
;;    --> user/add
;;        args: [1 2]
;;        returning: 3
;;    <-- user/add

;; With only a function, wrap returns a reusable one
(def add* (wrap add))
(add* 1 2)

;; Options go first, before the function, so a map argument is never
;; mistaken for options: (wrap count {:a 1}) => 1
(wrap {:log-args? false :redirect-stdout? false} add 1 2)
(wrap {} {:a 1} :a)                ; a map used as the function needs options in front

;; Inside a chain: a wrapped function works as a pass step
(bucket/pass (bucket/grab 5) (wrap inc))
```

Behaviour:

- **Errors short-circuit**: if any argument bucket has an error, the function isn't called.
- **Exceptions are caught**: the result keeps the first bucket's `:id`, `:name` and `:meta`, with the exception in `:errors`.
- **Identity**: the result keeps the first argument's `:id`/`:name`; every argument's `:meta` is merged.
- **Return either**: the function can return a plain value, or a bucket whose value, error, meta and logs are merged in (like `pass`).
- **Nesting**: wrapped calls made inside a wrapped function are indented beneath it;
  the `-->`/`<--` lines sit at the caller's level and the `<--` line names the
  function control returns to: `<-- user/inner (user/outer)`.

```clojure
(defn inner [x] (* 3 x))
(defn outer [x]
  (bucket/pass (wrap inner (bucket/grab (* 2 x)))
               (fn [v] (bucket/grab {:outer v}))))

(wrap outer (bucket/grab 5))
;; --> user/outer
;;     args: [5]
;;     --> user/inner
;;         args: [10]
;;         returning: 30
;;     <-- user/inner (user/outer)
;;     returning: {:outer 30}
;; <-- user/outer
```

#### How functions are named

Trace lines and skip warnings name the function from its `:name` metadata, or
else from the class the compiler generated for it:

| Function | Name |
|---|---|
| `inc`, `/` | `clojure.core/inc`, `clojure.core//` |
| `Math/abs`, `String/.toUpperCase`, `ArrayList/new` | `Math/abs`, `String/.toUpperCase`, `ArrayList/new` (no package) |
| `(comp inc inc)`, `(partial + 1)` | `clojure.core/comp/fn`, `clojure.core/partial/fn` |
| an anonymous fn made inside `my.app/handler` | `my.app/handler/fn` |
| a top-level `(fn [x] (inc x))` | `my.app/fn` |
| a `letfn` or named `(fn price [...])` | `my.app/price` |

Java method names come from the compiler's naming of generated classes; if a
future Clojure changes it, they fall back to the raw class name. To choose the
name yourself, pass `:fn-name` to `wrap` or `bucketize`:

```clojure
(wrap {:fn-name "absolute value"} Math/abs -3)
;; --> absolute value
```

#### Tracing existing code

`wrap` changes a function's contract (it returns a bucket), so it can't be
dropped into code that expects the original. To see what existing code does
without changing it, funnel its functions and call them through `fill`:

```clojure
(defn total [xs] (reduce + xs))
(defn report [xs] (str "total=" (total xs)))

(bucket/funnel! #'total #'report)   ; or a whole namespace: (bucket/funnel! 'my.app)

(report [1 2 3])                    ; => "total=6", unchanged, nothing recorded

(bucket/fill report [1 2 3])        ; like (report [1 2 3]), but fills a bucket
;; => Bucket with :value "total=6" and logs:
;;    --> my.app/report
;;        args: [[1 2 3]]
;;        --> my.app/total
;;            args: [[1 2 3]]
;;            returning: 6
;;        <-- my.app/total (my.app/report)
;;        returning: "total=6"
;;    <-- my.app/report

(bucket/unfunnel!)                  ; everything, or name vars/namespaces

(bucket/with-funnels [#'total #'report]   ; scoped
  (fn [] (bucket/fill report [1 2 3])))
```

- Funneled functions take, return and throw exactly what they did before.
  Outside `fill` they call the original after one check.
- Inside `fill`, exceptions propagate through your code as before (its own
  `try`/`catch` still works) and the trace shows where they were thrown; one
  that escapes the function given to `fill` becomes the bucket's error.
  Printed output is captured.
- The trace follows `future` and `pmap`; other threads are unaffected.
- `fill` takes a function and its arguments, like `apply`. Pass the function,
  not the result of calling it: in `(bucket/fill (report [1 2 3]))` the call has
  already run, unrecorded, before `fill` sees it, so that throws. For a block of
  code, pass a function of no arguments: `(bucket/fill (fn [] (load) (report xs)))`.
- `(partial bucket/fill report)` is a step, so funneled code drops into `pass`,
  `brigade` and `gather-with`:
  ```clojure
  (def bill (bucket/brigade (partial bucket/fill legacy/checkout) add-tax charge))
  ```
- An options map may come first, `(bucket/fill {:name "job"} report xs)`:
  `:log-limits`, `:args-limits`, `:return-limits`, `:secret-keys`,
  `:check-secrets?`, `:log-return?`, `:spacing`, `:capture-stdout?`, `:name`,
  `:meta`.

It works by replacing the var's function, so only calls through the var are
seen: not inlined functions (`+`, `inc`, most of `clojure.core`), code compiled
with direct linking, or local functions. Macros, multimethods and protocol
methods are skipped, and `clojure.*` and bucket's own namespaces can't be
funneled.

#### Limiting logged values

The `args:` and `returning:` lines are cut down so large or infinite values stay
cheap to log. The value itself is never changed.

| Limit | Default | Shown when cut |
|---|---|---|
| `:max-items` | 25 | elements per collection, then `...+75` (or `...` for an infinite seq) |
| `:max-depth` | 6 | nesting levels, deeper collections become `#` |
| `:max-string` | 200 | characters per string, then `...+300 chars` |
| `:max-lines` | 40 | lines of a pretty-printed entry, then `...+12 lines` |
| `:max-chars` | 4000 | characters of the whole entry |

Change them per line, per value, or everywhere. A map overrides the keys it
names (`nil` turns one limit off); `false` turns all limits off:

```clojure
(wrap {:log-limits {:max-items 5}} f x)         ; both lines
(wrap {:args-limits {:max-string nil}} f x)     ; args: only, on top of :log-limits
(wrap {:return-limits false} f x)               ; returning: in full

(require '[bucket.log.limit :as limit])
(wrap f (limit/unlimited big-vector))           ; this value (and what's inside) in full
(wrap f (limit/with-limits rows {:max-items 100}))

(binding [limit/*limits* (assoc limit/default-limits :max-lines 10)] ...)
```

Per-value limits are metadata, so they work on collections, not on strings or
numbers.

**Lazy values are not realized by logging.** Realizing a lazy sequence runs code
(`map`, `iterate`, `repeatedly`...), so by default the logs show only the part
that already exists:

```
returning: <lazy, unrealized>      ; nothing realized yet
returning: (0 1 2 <unrealized>)    ; someone already consumed three items
```

The cost is that an exception inside a lazy result is thrown later, by whoever
consumes it, and the bucket looks successful. To have it caught in the bucket,
realize it with `:realize`, a key in the same limits maps:

| `:realize` | Behavior |
|---|---|
| `:never` (default) | nothing is realized |
| `:shown` | realize as much as is shown (up to `:max-items`) |
| `:all` | realize the whole value first (never finishes on an infinite sequence) |

```clojure
(wrap {:return-limits {:realize :all}} f rows)   ; errors in f's lazy result land in the bucket
```

With `:shown` and `:all`, an exception thrown while realizing becomes a bucket
error. `future`, `promise`, `delay` and atoms are never forced. Setting `:realize`
per value with `with-limits` is unreliable for lazy seqs (attaching metadata
realizes the first chunk); use the per-call or per-line options. Often the
simplest fix is in the function: return `(vec ...)` or `(doall ...)`.

`spill`'s bucket and meta printouts follow the same rule (without size limits),
so a bucket holding an infinite sequence can be printed.

#### Marking secret values

Mark a value to keep it out of every log and printout. A marked value prints as
`<redacted>` with `pr`, `str`, `println` and `pprint`, in logs, in `spill`, and in
EDN/JSON serialization. Deref it (or `secret/reveal` it) to use it.

`wrap` and `bucketize` unwrap marked arguments for you, so ordinary functions
work on them unchanged:

```clojure
(require '[bucket.log.secret :as secret])

(defn check-password [user pw] (= [user pw] ["ann" "correct horse"]))

(wrap check-password "ann" (secret/mark "correct horse"))
;; value: true
;; args: ["ann" <redacted>]
```

Marked values are unwrapped at any depth of maps, vectors, sets and lists
(`{:user "ann" :pw (secret/mark "x")}` works too); lazy sequences are left
alone. While the function runs, the revealed strings are hidden from
everything bucket records: printed output, `args:` lines of nested wrapped
calls, the `returning:` line, and error messages, `ex-data` and stack traces,
including when the bucket is printed or serialized later.

Two limits:
- The bucket's `:value` is the function's result as is. If the function
  returns the secret, `:value` holds the plain string, and printing the bucket
  later shows it. Mark it again if you need to.
- Strings shorter than 4 characters are hidden only where they appear as a
  whole value, not inside other text, which would garble the logs.

For a function written to deref secrets itself, pass `{:unmark-args :never}`
(`:unmark-args :never` for `bucketize`). `secret/reveal` works on both marked
and plain values, so a function using it works either way.

#### Flagging secret keys

The automatic secret check is a heuristic, and when it fires it hides the whole
`args:` line. If you know which keys hold secrets, flag them. Their values are
then always logged as `<redacted>`, at any depth, and the rest of the line stays
readable:

```clojure
(def cfg {:host "db.local" :conn-str "postgres://u@h/db"})

;; per call
(wrap {:secret-keys #{:conn-str}} connect (bucket/grab cfg))
;; args: [{:host "db.local", :conn-str <redacted>}]

;; globally, for every wrapped call (nested ones too)
(require '[bucket.log.secret :as secret])
(secret/flag-keys! :conn-str :db/password)
(secret/unflag-keys! :db/password)

;; or for a scope
(binding [secret/*secret-keys* #{:conn-str}] ...)
```

Flagged keys are redacted in argument logs, in `spill`'s bucket and meta
output, and in serialization, even with `:check-secrets? false`. Keys match
exactly, so `:conn-str` and `"conn-str"` are different keys. Output that a
function prints itself is only redacted for marked values, not flagged keys.

Options (all default to on, except as noted):

| Option | Default | Effect |
|---|---|---|
| `:meta` | `:merge` | how argument and returned meta combine (see "Combining meta") |
| `:grab-args` | `:auto` | `:auto` grab arguments that aren't buckets, `:never` require buckets, `:always` grab every argument |
| `:catch-error?` | `true` | exceptions become the bucket's `:errors` |
| `:log-args?` | `true` | log `args: [...]` |
| `:log-limits` / `:args-limits` / `:return-limits` | `{}` | size limits for the logged values (see "Limiting logged values") |
| `:log-return?` | `true` | log `returning: <value>`, pretty-printed (not when the call failed) |
| `:check-secrets?` | `true` | redact password-like values in the `args:` and `returning:` lines |
| `:fn-name` | from `f` | the name in the `-->`/`<--` lines and skip warnings (see "How functions are named") |
| `:unmark-args` | `:auto` | pass marked arguments unwrapped and hide them during the call; `:never` passes them marked |
| `:secret-keys` | `#{}` | map keys whose values are always logged as `<redacted>` |
| `:log-function?` | `true` | `-->` / `<--` trace lines |
| `:spacing` | `4` | indent per nesting level |
| `:redirect-stdout?` | `true` | capture printed output into logs |

## Repository Structure

``` bash
bucket/
├── src/
│   ├── monad.clj                     # A plain monad: Monad protocol (pure, bind) + derived ops
│   ├── bucket.clj                    # Main API - grab, pass, stir-in, gather, ...
│   ├── util/                         # opts (option validation), format, output (:out modes), time, defaults
│   ├── schemas/                      # Malli schemas
│   └── bucket/                       # every top-level file is the front door to the same-named dir
│       ├── core/
│       │   ├── type.clj              # The Bucket type, what counts as a failure
│       │   ├── step.clj              # Running steps: absorb, skip, collect, invoke
│       │   ├── monad.clj             # Bucket's Monad instance + the extended operations
│       │   └── strategy.clj          # :meta / :logs / :errors combining strategies
│       ├── error.clj, error/         # Error entries, printing, handle
│       ├── log.clj, log/             # Log entries, filters, limits, printing, secrets
│       ├── meta.clj, meta/           # Meta printing
│       ├── spouts.clj, spouts/       # spill, pour-in, drain-*; reserve, pour, part, print
│       └── wrap.clj, wrap/           # wrap, trace (funnel!), wrapper/ steps
├── test/                             # clojure -M:test (mirrors src; test/bucket/api tests bucket.clj)
├── examples/usecases.clj             # clojure -M examples/usecases.clj -> examples/usecases.md
├── deps.edn
└── README.md
```


## Examples

### Example 1: Data Pipeline with Error Handling

```clojure
(require '[bucket :as b]
         '[bucket.log :as log]
         '[bucket.spouts :as spouts])

(defn fetch-user [id]
  (if (pos? id)
    (b/grab {:id id :name "Alice"}
      :logs (log/log [] (str "Fetched user " id)))
    (b/grab nil :errors [(Exception. "Invalid ID") "ID must be positive"])))

(defn enrich-user [user]
  (b/grab (assoc user :enriched true)
    :logs (log/log [] "Enriched user data")))

(defn format-user [user]
  (b/grab (str "User: " (:name user))
    :logs (log/log [] "Formatted user")))

;; Success case
(-> (fetch-user 42)
    (b/pass enrich-user)
    (b/pass format-user)
    (spouts/spill))
;; Prints all logs, returns: "User: Alice"

;; Error case - short-circuits after fetch
(-> (fetch-user -1)
    (b/pass enrich-user)      ; Never runs
    (b/pass format-user)      ; Never runs
    (spouts/spill :exit :fail))
;; Prints error, exits with code 1
```

### Example 2: Parallel Processing with gather

```clojure
(defn process-item [item]
  (b/grab (* item 2)
    :logs (log/log [] (str "Processed " item))))

;; Process multiple items
(->> [1 2 3 4 5]
     (b/gather-with process-item)
     (spouts/spill))
;; Returns: [2 4 6 8 10]
;; Logs show all processing steps
```

### Example 3: Complex Computation with Metadata

```clojure
(-> (b/grab {:amount 100 :currency "USD"}
      :meta {:user "alice" :request-id "xyz-123"})
    (b/pass (fn [data]
              (b/grab (update data :amount * 1.2)
                :logs (log/log [] "Applied tax"))))
    (b/pass (fn [data]
              (b/grab (assoc data :formatted
                        (str (:currency data) " " (:amount data)))
                :logs (log/log [] "Formatted output"))))
    (spouts/spill))
;; Result: {:amount 120.0 :currency "USD" :formatted "USD 120.0"}
;; Metadata preserved throughout
;; Value and logs written to both stdout and files (spill's default)
```

## Installation

### As a Git Dependency

Add to your `deps.edn`:

```clojure
{:deps {io.github.stoating/bucket
        {:git/url "https://github.com/stoating/bucket"
         :git/sha "..."}}}  ; Use latest commit SHA
```

### Fork and Experiment

1. **Clone the repository:**

   ```bash
   git clone https://github.com/stoating/bucket.git
   cd bucket
   ```

2. **Explore the tests:**

   ```bash
   clj -M:test
   ```

3. **Play in the REPL:**

   ```bash
   clj -M:dev
   ```

   ```clojure
   (require '[bucket :as b])
   (b/grab 42)
   ```

4. **Read the tests** - The `test/` directory contains comprehensive examples showing every feature in action

## Why "Bucket"?

Academic monad terminology can be intimidating:

- **return/pure** → **grab** (grab a bucket)
- **bind/flatMap** → **pass** (pass the bucket along)
- **fmap/map** → **stir-in** (stir something into the bucket)
- **join/flatten** → **consolidate** (consolidate nested buckets)
- **sequence** → **gather** (gather multiple buckets)
- **Kleisli composition (>=>)** → **brigade** (a line of steps passing the bucket hand to hand)

We prefer metaphors that make sense: you grab a bucket, pass it around, stir things into it, pour it into other buckets, and eventually spill out the contents. Much more intuitive than "monadic bind operations"!

## Testing

The library includes an extensive test suite with over 50 test namespaces covering:

- Core operations (grab, pass, stir-in)
- Combinators (gather, gather-with, consolidate, brigade)
- Spouts (spill, pour-in, drain-*)
- Error handling
- Logging
- Wrappers
- Serialization

Run tests with:

```bash
clj -M:test
```

## Schema Validation

The public functions carry [Malli](https://github.com/metosin/malli) function
schemas as `:malli/schema` metadata, and `src/schemas/` defines the Bucket,
log entry and error entry schemas. They are plain data: Bucket doesn't depend
on Malli or validate at runtime. To check calls during development, add Malli
to your own project and instrument the functions, e.g. with
`malli.instrument/collect!` and `malli.instrument/instrument!`.

## Contributing

Contributions welcome! Whether you:

- Found a bug
- Have a feature idea
- Want to improve documentation
- Want to add more tests

Feel free to open an issue or pull request.

## License

MIT License - See LICENSE file for details.

Copyright (c) 2025 stoating

---

## Happy Bucketing! 🪣

*Remember: A bucket a day keeps the imperative code away.*
