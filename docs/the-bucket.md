# The bucket

A bucket is a plain map. This page shows what is in it, how errors are
stored, what happens to exceptions, and how the meta of several buckets is
combined.

## What this page calls

- `b/grab`: makes a bucket, here with `:errors` and `:meta`.
- `b/stir-in`: applies a plain function to the value (see [`stir-in`](stir-in.md)).
- `b/gather`: combines buckets into a new one (see [`gather`](gather.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## What a bucket holds

```clojure no-run
{:id "01HMXYZ..."    ; a ULID, always present
 :name "ann"         ; only present when you give one
 :meta {}            ; metadata
 :value 42           ; your value
 :logs []            ; log entries
 :errors []}         ; error entries; non-empty means the bucket has failed
```

A bucket has failed when `:errors` isn't empty, whatever the entries
contain.

```clojure
(-> (b/grab 42 :name "answer")  ;; a new bucket named answer, holding 42
    (dissoc :id))
;; => {:name "answer", :meta {}, :value 42, :logs [], :errors []}
```

## Error entries

Each error is turned into a map, however you give it, with a `:kind`
saying where it came from:

| You pass | Entry |
|---|---|
| an exception `e` | `{:kind :reported :exception e :message (ex-message e)}` |
| a string | `{:kind :reported :message "..."}` |
| a map | kept as it is, with `:kind :reported` added when it has none |
| `nil` | `{:kind :reported}`: an error with no details is still an error |
| anything else `x` | `{:kind :reported :data x}` |

The four kinds:

- `:reported`: a failure your code reported, like "no email for Bob".
  Everything you pass is reported, an `ex-info` included.
- `:thrown`: an exception thrown inside a step and caught by bucket
  (`pass`, `wrap`, `fill`, `bucketize`, ...). Only bucket makes these.
  Often a bug or an outage rather than an expected outcome.
- `:invalid`: a value that failed validation: [`check`](check.md) rejected
  it, or bucket caught an exception marked `:bucket.error/invalid true`.
  Bad input rather than a bug.
- `:misuse`: bucket telling you it was called wrongly, like a step that
  returned a plain value instead of a bucket. Always a bug in the calling
  code.

They are all failures: any of them stops the steps after it. The kind
matters when you handle them: `recover`'s `:recover-if` option, with
`error/reported?`, `error/thrown?`, `error/invalid?` or `error/misuse?`, recovers from the
expected failures without hiding the bugs (see [`recover`](recover.md)).

Stack traces are rendered from `:exception` when the bucket is printed.
They're never stored.

```clojure
(-> (b/grab nil :errors ["no email for Bob" {:message "too young" :age 15}])  ;; a new failed bucket with two errors
    :errors)
;; => [{:kind :reported, :message "no email for Bob"} {:message "too young", :age 15, :kind :reported}]
```

When buckets are combined (`gather`, `pour-in`, `wrap` with several
arguments), each log and error entry records where it came from under
`:bucket`: the id of its bucket. An entry without `:bucket` belongs to the
bucket holding it.

## Failures don't escape

At runtime, nothing throws out of a bucket. An exception inside a step
or a `stir-in` function becomes a `:thrown` error; a step that returns something other than a
bucket, and consolidating a non-bucket, become `:misuse` errors:

```clojure
(-> (b/grab 0)                    ;; a new bucket holding 0
    (b/stir-in (fn [n] (/ 10 n)))  ;; the function throws: this bucket fails instead
    (spouts/spill))                ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (thrown): ArithmeticException: Divide by zero
;;     stacktrace:
;;   java.lang.ArithmeticException: Divide by zero
;;   ...
;;   === Bucket Value ===
;;   nil
```

That includes `AssertionError` (failed `:pre`/`:post` and `assert`) and
`StackOverflowError`. Only errors meaning the JVM or the program itself is
broken are rethrown: `OutOfMemoryError` and other `VirtualMachineError`s,
and `LinkageError`s such as `NoClassDefFoundError`. An
`InterruptedException` is recorded as an error and the thread's interrupt
flag is set again, so cancellation (`future-cancel`, executor shutdown)
still works.

Mistakes that can be caught up front throw right away instead: an unknown
option, an invalid strategy, a non-bucket where a bucket is required.

```clojure
(b/grab 42 :nmae "answer")
;; throws: ExceptionInfo: grab: unknown option :nmae (:nmae -> did you mean :name?). Allowed: :errors, :logs, :meta, :name
```

## Combining meta

`pass`, `consolidate`, `recover`, `gather`, `gather-with`, `bucketize`,
`wrap` and `pour-in` take a `:meta-fn` option: a function called with the
metas of the buckets involved, in order (for `pass`: the incoming bucket's,
then the step's), returning the combined meta. The default is
`clojure.core/merge`, so later buckets win on conflicting keys.

| `:meta-fn` | Result |
|---|---|
| `merge` (default) | all merged, later buckets win on conflicting keys |
| `(fn [m & _] m)` | the first bucket's meta |
| `(fn [& ms] (last ms))` | the last bucket's meta |

`pour-in` also takes `:snapshot? true`, which keeps the poured-in bucket's
meta apart, under `:previous-buckets`.

```clojure
(-> [(b/grab 1 :meta {:source "import"})
     (b/grab 2 :meta {:trace-id "t-1" :source "api"})]
    (b/gather :meta-fn (fn [& metas] (first (filter :trace-id metas))))  ;; the first meta with a :trace-id
    :meta)
;; => {:trace-id "t-1", :source "api"}
```

## See also

[`grab`](grab.md) · [`fail`](fail.md) · [`failed?`](failed.md) ·
[Logging](logging.md) · [Secrets](secrets.md) · [index](README.md)
