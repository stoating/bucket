# `collect-logs`

`collect-logs` lists the log entries of several buckets in one vector,
each tagged with the bucket it came from: one timeline for a batch.

## What this page calls

- `legacy/order-total`: existing code. It returns the total of order
  lines, printing each line it prices.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `reserve/collect-logs`: the function this page is about.
- `log/print`: prints log entries the way [`spill`](spill.md) does.
- `log/filter`: keeps the log entries that match, here by level.

## How `collect-logs` works

```clojure no-run
(reserve/collect-logs buckets)   ; => [{:value ... :level ... :bucket "<id>"} ...]
```

1. Take each bucket's `:logs`, in bucket order.
2. Tag each entry with `:bucket`, the id of the bucket it came from
   (unless it already has one).
3. Return them all in one vector. Entries keep every key (`:time`,
   `:level`, `:indent`, ...), so the result is a log vector like any
   other: print it, filter it, sort it by `:time`.

## Before: the legacy code

Two legacy calls print to the same console. Which line belongs to which
call?

```clojure
(do (legacy/order-total ["apple:4"])
    (legacy/order-total ["pear:2"]))
;; => 1.5
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x pear
```

## After: with `collect-logs`

```clojure
(def runs (map (fn [lines] (wrap legacy/order-total lines)) [["apple:4"] ["pear:2"]]))  ;; one bucket per call

(count (reserve/collect-logs runs))  ;; both buckets' logs, in one vector
;; => 10

(first (reserve/collect-logs runs))  ;; one entry, tagged with its bucket's id
;; => {:indent 0, :time ..., :level :info, :value "--> legacy.shop/order-total", :indent-next 4, :call {:event :enter, :fn "legacy.shop/order-total"}, :bucket "..."}
```

Each entry is the log entry of its bucket with `:bucket` added, the id it
came from. Printed, the entries make one readable timeline:

```clojure
(-> (reserve/collect-logs runs)  ;; both buckets' logs, in one vector
    (log/print :out :stdout))    ;; print them as spill would
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:4"]]
;;   ... INFO    :    pricing 4 x apple
;;   ... INFO    :    returning: 2.0
;;   ... INFO    :<-- legacy.shop/order-total
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["pear:2"]]
;;   ... INFO    :    pricing 2 x pear
;;   ... INFO    :    returning: 1.5
;;   ... INFO    :<-- legacy.shop/order-total
```

Pick out the warnings of a batch, with the bucket each came from:

```clojure
(def checkouts (map (b/brigade shop/checkout (wrap shop/add-shipping))  ;; checkout, then shipping: one bucket per line
                    ["apple:4" "kiwi:2"]))

(-> (reserve/collect-logs checkouts)      ;; all their logs, in one vector
    (log/filter :level [:gte :warning]))  ;; keep warnings and worse
;; => [{:indent 0, :time ..., :level :warning, :value "skipped pass shop/add-shipping: the bucket has 1 error", :bucket "..."}]
```

## See also

[`collect-errors`](collect-errors.md) · [`log-metrics`](log-metrics.md) ·
[`drain-logs`](drains.md) · [index](README.md)
