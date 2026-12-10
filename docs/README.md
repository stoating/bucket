# Bucket function guide

One page per function of `bucket`, `bucket.spouts`, `bucket.spouts.reserve`
and `bucket.wrap`. Each page shows:

- **Basic usage**: what it does, on small values.
- **Starting from legacy code**: using it with existing code that returns
  plain values, prints, and throws.
- **In a bucket-friendly codebase**: using it with steps written for bucket.
- **With other bucket functions**: how it combines with the rest of the API.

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

Pages use these aliases: `b` (bucket), `spouts`, `reserve`, `log`, `secret`,
`str`, and `wrap` referred from `bucket.wrap`.

## Pages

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
- [`recover`](recover.md): handle a failure

**Many buckets**
- [`gather`](gather.md): combine buckets, keeping every error
- [`gather-with`](gather-with.md): run a step over items and gather
- [`pour-in`](pour-in.md): pour one bucket into another

**Getting things out**
- [`spill`](spill.md): print or save, and return the value
- [`drain-*`](drains.md): take one part
- [`print`](print.md): print the whole bucket
- [`serialize-bucket`](serialize-bucket.md): EDN or JSON text
- [`summarize`](summarize.md): a small description of a bucket
- [`log-metrics`](log-metrics.md): counts and timing of the logs
- [`collect-errors`](collect-errors.md), [`collect-logs`](collect-logs.md):
  entries of many buckets, tagged with their source

**Calling and tracing existing code**
- [`wrap`](wrap.md): call a function, get a traced bucket
- [`fill`](fill.md): trace a call without changing the code
- [`funnel!` / `unfunnel!`](funnel.md): choose what `fill` traces
- [`with-funnels`](with-funnels.md): funnel for the length of one call

## Keeping the pages correct

Every `clojure` block on these pages is run by [check.clj](check.clj), which
compares each `;; =>` comment with the real result and each `;; prints:`
line with the real output (a leading `...` stands for a timestamp). Blocks
fenced as `clojure no-run` are only shown. Run it after changing behaviour:

```
clojure -M docs/check.clj
```

It ends with "N pages, 0 failing" and exits 1 when a page is wrong. Files a
page writes go under `out/docs/`, which the run removes again.
