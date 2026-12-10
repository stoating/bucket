# `collect-errors`

All the error entries of several buckets, in order, each tagged with
`:bucket`, the id of the bucket it came from. The buckets themselves are not
combined (that is [`gather`](gather.md)'s job).

```clojure no-run
(reserve/collect-errors buckets)   ; => [{:message ... :bucket "<id>"} ...]
```

## Basic usage

```clojure
(let [results (map shop/checkout ["apple:4" "kiwi:2" "fig:1"])
      errors (reserve/collect-errors results)]
  [(map :message errors)
   (= (map :bucket errors) (map :id (filter b/failed? results)))])
;; => [("no price for kiwi" "no price for fig") true]
```

## Starting from legacy code

Run legacy calls one by one, keep the successful values, and list every
failure with the input it came from:

```clojure
(let [lines ["apple:4" "kiwi:2" "pear:x"]
      results (map (fn [line] (wrap {:fn-name "order-total"} legacy/order-total [line])) lines)
      line-of (zipmap (map :id results) lines)]
  (map (fn [error] [(line-of (:bucket error)) (:message error)])
       (reserve/collect-errors results)))
;; => (["kiwi:2" "no price for kiwi"] ["pear:x" "bad quantity in \"pear:x\""])
```

## In a bucket-friendly codebase

Keep processing the good results while building an error report for the
rest:

```clojure
(let [results (map shop/checkout ["apple:4" "kiwi:2" "pear:2"])]
  {:totals (->> results
                (remove b/failed?)
                (map (comp :total spouts/drain-value)))
   :errors (map :message (reserve/collect-errors results))})
;; => {:totals (2.0 1.5), :errors ("no price for kiwi")}
```

## With other bucket functions

[`gather`](gather.md) gives the same errors, but makes one failed bucket of
everything; `collect-errors` leaves the buckets as they are:

```clojure
(let [results (map shop/checkout ["kiwi:2" "pear:2"])]
  (= (map :message (spouts/drain-errors (b/gather results)))
     (map :message (reserve/collect-errors results))))
;; => true
```

## See also

[`collect-logs`](collect-logs.md) · [`gather`](gather.md) ·
[`drain-errors`](drains.md) · [index](README.md)
