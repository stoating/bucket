# `log-metrics`

`log-metrics` counts a bucket's log entries, per level, and measures the
time between the first and the last: a quick way to see how long a call
took and whether anything was skipped.

## What this page calls

- `legacy/order-total`: existing code. It returns the total of order
  lines, printing each line it prices.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `shop/checkout`, `shop/add-shipping`: a step and a plain function
  written for bucket.
- `reserve/log-metrics`: the function this page is about.

## How `log-metrics` works

```clojure no-run
(reserve/log-metrics bucket)
```

It reads the `:logs` vector and returns:
- `:total-logs`: the number of entries;
- `:log-levels`: how many of each level, like `{:info 5 :warning 1}`;
- `:first-timestamp`, `:last-timestamp`: the `:time` of the first and last
  entries, in epoch milliseconds;
- `:time-span`: the milliseconds between them (`nil` with fewer than two
  entries).

## Before: the legacy code

How long did this take? The legacy code doesn't say:

```clojure
(legacy/order-total ["apple:4" "pear:2"])
;; => 3.5
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x pear
```

## After: with `log-metrics`

```clojure
(-> (wrap legacy/order-total ["apple:4" "pear:2"])  ;; call order-total: a new bucket with the result and trace
    reserve/log-metrics)                            ;; count and time its logs
;; => {:total-logs 6, :log-levels {:info 6}, :first-timestamp ..., :last-timestamp ..., :time-span ...}
```

The six entries are the trace of the call; the time span is how long it
ran. A skipped step shows up as a warning, which makes a quick alert for a
batch run:

```clojure
(-> (b/grab "kiwi:2")              ;; a new bucket holding "kiwi:2"
    (b/pass shop/checkout)         ;; run checkout on the contents: it fails; its error is poured in
    (b/stir-in shop/add-shipping)  ;; failed: skipped, with a warning
    reserve/log-metrics)           ;; count and time its logs
;; => {:total-logs 2, :log-levels {:info 1, :warning 1}, :first-timestamp ..., :last-timestamp ..., :time-span ...}
```

## See also

[`summarize`](summarize.md) · [`collect-logs`](collect-logs.md) ·
[index](README.md)
