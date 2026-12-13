# Bucket function guide

One page per function of `bucket`, `bucket.spouts`, `bucket.spouts.reserve`
and `bucket.wrap`, and one for `bucket.export`. Each page is a short walkthrough for someone new to the
library:

1. **What this page calls**: every function the examples use, in one line
   each.
2. **How it works**: what the function does inside, step by step, and what
   to expect in the output.
3. **The monad underneath** (only for functions built on a monad operation:
   `grab`, `pass`, `stir-in`, `consolidate`, `brigade`, `gather`,
   `gather-with`, `bucketize`, `wrap`, `wrap-ns`): the plain operation from
   [src/monad.clj](../src/monad.clj) next to the bucket version, on the same
   input, and what the bucket version adds that isn't part of the monad.
4. **Before**: the legacy code called as it is, with everything it prints,
   returns or throws.
5. **After**: the same work done with the function, and the full output of
   the resulting bucket.

## The example code

Every page builds on two small shops selling the same fruit, defined in
[setup.clj](setup.clj):

- `legacy.shop` (aliased `legacy`) is existing code: `parse-line`,
  `unit-price`, `line-total` and `order-total` take and return plain values,
  print as they go, and throw on bad input.
- `shop` is the same shop written for bucket: `parse-line` and `price` are
  steps (value → bucket) that log what they did, `checkout` is the two as a
  [`brigade`](brigade.md), and `add-shipping` is a plain function.

```clojure no-run
(legacy/order-total ["apple:4" "pear:2"])  ; => 3.5, prints "pricing 4 x apple" ...
(legacy/order-total ["kiwi:2"])            ; throws "no price for kiwi"

(shop/checkout "pear:2")   ; => bucket, value {:sku "pear" :qty 2 :total 1.5}, 2 log lines
(shop/checkout "kiwi:2")   ; => failed bucket, error "no price for kiwi"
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
(-> (b/grab "pear:2")             ;; a new bucket holding "pear:2"
    (b/pass shop/parse-line)      ;; run parse-line on the contents; pour its result and logs into this bucket
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
```

## Seeing a whole bucket

The examples end with [`spill`](spill.md), as a program would:
`(spouts/spill bucket :out :stdout)` prints the bucket's logs (with a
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
- [`bucketize`](bucketize.md): make a plain function take buckets
- [`recover`](recover.md): handle a failure, or with `:when` only the
  ones you expect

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
- [`funnel!` / `unfunnel!`](funnel.md): choose what `fill` traces
- [`with-funnels`](with-funnels.md): funnel for the length of one call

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
