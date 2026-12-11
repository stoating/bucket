# `summarize`

`summarize` describes a bucket in a small map: its identity, how many logs
and errors it has, and what type of value it holds. Use it where the whole
bucket would be too much to print or send.

## What this page calls

- `legacy/order-total`: existing code. It returns the total of order
  lines and throws for a fruit it has no price for.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `b/gather-with`, `shop/checkout`: run a step over a batch, into one
  bucket (see [`gather-with`](gather-with.md)).
- `reserve/summarize`: the function this page is about.

## How `summarize` works

```clojure no-run
(reserve/summarize bucket)
```

It builds a map from the bucket:
- `:id`, `:meta`, and `:name` when the bucket has one;
- `:log-count` and `:error-count`;
- `:value-type`: `:nil`, `:string`, `:number`, `:boolean`, `:map`,
  `:vector`, `:seq` or `:unknown`. The value itself is left out.

## Before: the legacy code

```clojure
(legacy/order-total ["apple:4" "pear:2"])
;; => 3.5
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x pear
```

## After: with `summarize`

```clojure
(-> (wrap legacy/order-total ["apple:4" "pear:2"])  ;; call order-total: a new bucket with the result and trace
    reserve/summarize)                              ;; describe it in a small map
;; => {:id "...", :meta {}, :log-count 6, :error-count 0, :value-type :number}

(-> (wrap legacy/order-total ["apple:4" "kiwi:2"])  ;; call order-total: a failed bucket with the trace
    reserve/summarize)                              ;; describe it in a small map
;; => {:id "...", :meta {}, :log-count 5, :error-count 1, :value-type :nil}
```

The logs counted are the `-->`, `args:`, printed and `<--` lines of the
trace. A one-line status for a whole batch:

```clojure
(let [batch (b/gather-with shop/checkout ["apple:4" "kiwi:2" "fig:1"])  ;; one bucket for the batch
      {:keys [log-count error-count]} (reserve/summarize batch)]        ;; its counts
  (str "nightly: " log-count " logs, " error-count " errors"))
;; => "nightly: 4 logs, 2 errors"
```

## See also

[`log-metrics`](log-metrics.md) · [`serialize-bucket`](serialize-bucket.md) ·
[index](README.md)
