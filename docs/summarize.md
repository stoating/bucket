# `summarize`

A small map describing a bucket: its id, name and meta, how many logs and
errors it has, and the type of its value. Handy where the whole bucket would
be too much to print or send.

```clojure no-run
(reserve/summarize bucket)
;; => {:id ... :name ... :meta {...} :log-count n :error-count n :value-type :map}
```

## Basic usage

```clojure
(-> (shop/checkout "pear:2")
    reserve/summarize
    (dissoc :id))
;; => {:meta {}, :log-count 2, :error-count 0, :value-type :map}

(-> (shop/checkout "kiwi:2")
    reserve/summarize
    (select-keys [:error-count :value-type]))
;; => {:error-count 1, :value-type :nil}
```

## Starting from legacy code

Summaries of wrapped legacy calls are a quick health check across many
inputs: how many failed, how much they logged:

```clojure
(->> ["apple:4" "kiwi:2" "pear:x"]
     (map (fn [line] (wrap legacy/order-total [line])))
     (map reserve/summarize)
     (map :error-count))
;; => (0 1 1)
```

## In a bucket-friendly codebase

Put a summary in a metric, a status endpoint or a one-line log, instead of
the whole bucket:

```clojure
(let [{:keys [name log-count error-count]} (reserve/summarize (b/grab 1 :name "nightly"))]
  (str name ": " log-count " logs, " error-count " errors"))
;; => "nightly: 0 logs, 0 errors"
```

## With other bucket functions

Summarise a [`gather`](gather.md)ed batch: one count for all its errors:

```clojure
(->> ["apple:4" "kiwi:2" "fig:1"]
     (b/gather-with shop/checkout)
     reserve/summarize
     :error-count)
;; => 2
```

## See also

[`log-metrics`](log-metrics.md) · [`serialize-bucket`](serialize-bucket.md) ·
[index](README.md)
