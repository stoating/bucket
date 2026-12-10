# `log-metrics`

Counts and timing of a bucket's logs: how many entries, how many per level,
the first and last timestamps and the time between them (in milliseconds).

```clojure no-run
(reserve/log-metrics bucket)
;; => {:total-logs n :log-levels {:info n ...} :first-timestamp t :last-timestamp t :time-span ms}
```

## Basic usage

```clojure
(-> (shop/checkout "pear:2")
    reserve/log-metrics
    (select-keys [:total-logs :log-levels]))
;; => {:total-logs 2, :log-levels {:info 2}}

;; a skipped step shows up as a warning
(-> (b/grab "kiwi:2")
    (b/pass shop/checkout)
    (b/stir-in shop/add-shipping)
    reserve/log-metrics
    :log-levels)
;; => {:info 1, :warning 1}
```

## Starting from legacy code

How long did a legacy call take, between its first and last log line?

```clojure
;; a zero-argument function is called as ((wrap f))
(let [metrics (reserve/log-metrics ((wrap (fn [] (Thread/sleep 20) :done))))]
  [(:total-logs metrics) (>= (:time-span metrics) 20)])
;; => [4 true]
```

## In a bucket-friendly codebase

Alert on warnings in a batch run: skipped steps are logged as warnings, so
their count is a quick signal:

```clojure
(let [run (b/gather-with (b/brigade shop/checkout (b/bucketize shop/add-shipping))
                         ["apple:4" "kiwi:2" "fig:1"])
      warnings (get-in (reserve/log-metrics run) [:log-levels :warning] 0)]
  (if (pos? warnings) (str warnings " steps skipped") "clean run"))
;; => "2 steps skipped"
```

## With other bucket functions

Combine with [`summarize`](summarize.md) for a compact report of a run:

```clojure
(let [run (b/gather-with shop/checkout ["apple:4" "pear:2"])]
  (merge (select-keys (reserve/summarize run) [:error-count])
         (select-keys (reserve/log-metrics run) [:total-logs])))
;; => {:error-count 0, :total-logs 4}
```

## See also

[`summarize`](summarize.md) · [`collect-logs`](collect-logs.md) ·
[index](README.md)
