# Bucket function guide

One page per function of `bucket`, `bucket.spouts`, `bucket.spouts.reserve`
and `bucket.wrap`, and one for `bucket.export`. Each page is a short walkthrough for someone new to the
library:

1. **What this page calls**: every function the examples use, in one line
   each.
2. **Signature and options**: how to call the function, and every option
   it takes, with its default and what it does.
3. **How it works**: what the function does inside, step by step, and what
   to expect in the output.
4. **The monad underneath** (only for functions built on a monad operation:
   `grab`, `pass`, `stir-in`, `consolidate`, `brigade`, `gather`,
   `gather-with`, `bucketize`, `step`, `trace`, `wrap`, `wrap-ns`): the plain operation from
   [src/monad.clj](../src/monad.clj) next to the bucket version, on the same
   input, and what the bucket version adds that isn't part of the monad.
5. **Before**: the legacy code called as it is, with everything it prints,
   returns or throws.
6. **After**: the same work done with the function, and the full output of
   the resulting bucket.

## The example code

Every page builds on the user sign-up from the [README](../README.md),
written twice, and defined in [setup.clj](setup.clj):

- `legacy.signup` (aliased `legacy`) is existing code: `check-email`,
  `check-age`, `create-account`, `register` and `register-all` take and
  return users, print as they go, and throw when a check fails.
- `signup` is the same sign-up written for bucket: `check-email`,
  `check-age` and `create-account` are steps (value → bucket) that log
  what they did, `register` is the three as a [`brigade`](brigade.md),
  and `greeting` is a plain function.
- `ann`, `bob`, `cy` and `dee` are the users. Bob has no email and Cy is
  under 18; Ann and Dee sign up fine.

```clojure no-run
(legacy/register-all [ann dee])  ; => both users, active; prints "creating account for Ann" ...
(legacy/register-all [ann bob])  ; throws "no email for Bob"

(signup/register ann)  ; => bucket, value Ann with :active? true, 3 log lines
(signup/register bob)  ; => failed bucket, error "no email for Bob"
```

## Reading the examples

Examples are written one bucket call per line, each with a comment on the
right saying how to read it: what the call does, and which bucket comes
out of it. Most calls work on the contents of the bucket they were given
and keep that bucket (same id and name): `stir-in` puts a function's
result back in, and `pass` pours in the bucket a step returns. `grab`,
`fill`, `gather` and `gather-with` make a new bucket, and so does `wrap`
unless its first argument is a bucket, which it then continues.

```clojure no-run
(-> (b/grab ann)                  ;; a new bucket holding Ann
    (b/pass signup/check-email)   ;; run check-email on the contents; pour its result and logs into this bucket
    (spouts/spill))  ;; print the bucket; return its value
```

## Seeing a whole bucket

The examples end with [`spill`](spill.md), as a program would:
`(spouts/spill bucket)` prints the bucket's logs (with a
timestamp and level), then its errors, then its value, and returns the
value. So the output under each example is everything the bucket holds.

Pages use these aliases: `b` (bucket), `spouts`, `reserve`, `log`, `error`, `export`, `secret`,
`str`, `wrap` and `wrap-ns` referred from `bucket.wrap`, and, for the monad sections,
`monad` (the plain monad), `instrument` (`monad.instrument`) and `bucket-monad` (`bucket.core.monad`, whose
`instance` is the bare Bucket monad).

## Pages

**The basics**

- [The bucket](the-bucket.md): what a bucket holds, error entries and
  their kinds, what happens to exceptions, combining meta
- [Logging](logging.md): log levels, nesting and filtering
- [Secrets](secrets.md): keep passwords and tokens out of every log
- [Legacy and bucket code, side by side](side-by-side.md): `pass`,
  `stir-in` and `fill` on plain functions and on steps, and what each puts
  in the bucket

**Making and checking buckets**
- [`grab`](grab.md): put a value in a bucket
- [`fail`](fail.md): add errors to a bucket
- [`failed?`](failed.md): did it fail?
- [`bucket?`](is-bucket.md): is this a bucket?

**Running steps**
- [`pass`](pass.md): run a step (value → bucket)
- [`stir-in`](stir-in.md): apply a plain function
- [`brigade`](brigade.md): line steps up into one
- [`consolidate`](consolidate.md): flatten a bucket of a bucket
- [`step`](step.md): make a plain function a step (printed lines as
  logs, exceptions as errors)
- [`trace`](trace.md): record a step's calls (`-->`, `args:`,
  `returning:`, `<--`)
- [`bucketize`](bucketize.md): make a plain function take buckets
- [`recover`](recover.md): handle a failure, or with `:when` only the
  ones you expect
- [`check`](check.md): fail the bucket when its value doesn't pass a
  predicate (plain, malli, clojure.spec, ...)

**Many buckets**
- [`gather`](gather.md): combine buckets, keeping every error
- [`gather-with`](gather-with.md): run a step over items and gather
- [`pour-in`](pour-in.md): pour one bucket into another

**Getting things out**
- [`spill`](spill.md): print or save, and return the value
- [`drain-*`](drains.md): take one part
- [`print`](print.md): print the whole bucket
- [`serialize-bucket`](serialize-bucket.md): EDN or JSON text
- [Exporting](export.md): logs and errors as JSON lines, ECS or
  OpenTelemetry, and traced calls as OpenTelemetry spans
- [`summarize`](summarize.md): a small description of a bucket
- [`log-metrics`](log-metrics.md): counts and timing of the logs
- [`collect-errors`](collect-errors.md), [`collect-logs`](collect-logs.md):
  entries of many buckets, tagged with their source

**Calling and tracing existing code**
- [`wrap`](wrap.md): call a function, get a traced bucket
- [`wrap-ns`](wrap-ns.md): every function of a namespace, wrapped
- [Instrumenting a file](instrumenting-a-file.md): some functions as
  bucket steps, others as another monad (a walkthrough)
- [`fill`](fill.md): trace a call without changing the code
- [`trace!` / `untrace!`](trace-vars.md): choose what `fill` traces
- [`with-tracing`](with-tracing.md): trace for the length of one call

## Keeping the pages correct

Every `clojure` block on these pages is run by [check.clj](check.clj).
Blocks fenced as `clojure no-run` are only shown. After each form it checks:

- `;; => value`: the result, compared with `=`. When it contains `...`, it
  is compared as printed text, `...` standing for text that changes (an
  id, a time).
- `;; throws: Class: message`: the form throws this.
- `;; prints:` and the lines under it: the whole printed output, in order.
  Blank lines and indentation are ignored, `...` within a line stands for
  any text (a timestamp, an id), and a line of just `...` for any number
  of lines (a stack trace).

Run it after changing behaviour:

```
clojure -M docs/check.clj
```

It ends with "N pages, 0 failing" and exits 1 when a page is wrong; for a
wrong `prints:` it shows what was really printed. Files a page writes go
under `out/docs/`, which the run removes again.
