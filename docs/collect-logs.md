# `collect-logs`

All the log entries of several buckets, in bucket order, each tagged with
`:bucket`, the id of the bucket it came from. Entries keep every key
(`:time`, `:level`, `:indent`, ...).

```clojure no-run
(reserve/collect-logs buckets)   ; => [{:value ... :level ... :bucket "<id>"} ...]
```

## Basic usage

```clojure
(->> ["apple:4" "pear:2"]
     (map shop/checkout)
     reserve/collect-logs
     (map :value))
;; => ("parsed apple:4" "priced 4 x apple" "parsed pear:2" "priced 2 x pear")
```

## Starting from legacy code

Gather the traces of independent legacy calls into one timeline, sorted by
time, to see how they interleaved:

```clojure
(->> [["apple:4"] ["pear:2"]]
     (map (fn [lines] (wrap legacy/order-total lines)))
     reserve/collect-logs
     (sort-by :time)
     (map :value)
     (filter (fn [line] (str/starts-with? line "pricing"))))
;; => ("pricing 4 x apple" "pricing 2 x pear")
```

## In a bucket-friendly codebase

Pick out the warnings of a batch, with the bucket each came from:

```clojure
(let [results (map (b/brigade shop/checkout (b/bucketize shop/add-shipping))
                   ["apple:4" "kiwi:2"])
      warnings (filter (fn [entry] (= :warning (:level entry)))
                       (reserve/collect-logs results))]
  [(count warnings) (= (:bucket (first warnings)) (:id (second results)))])
;; => [1 true]
```

## With other bucket functions

Filter the collected entries with [`log/filter`](../README.md#logging), which
works on any log vector:

```clojure
(-> (map (b/brigade shop/checkout (b/bucketize shop/add-shipping)) ["apple:4" "kiwi:2"])
    reserve/collect-logs
    (log/filter :level [:gte :warning])
    count)
;; => 1
```

## See also

[`collect-errors`](collect-errors.md) · [`log-metrics`](log-metrics.md) ·
[`drain-logs`](drains.md) · [index](README.md)
