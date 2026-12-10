# `gather-with`

Run a step on each item and [`gather`](gather.md) the results: the value is
the vector of results, and every failure is kept. Each call is protected like
a [`pass`](pass.md) step.

```clojure no-run
(b/gather-with step items)
(b/gather-with step items :logs :concat :meta :merge :errors :collect)
```

## Basic usage

```clojure
(->> ["apple:4" "pear:2" "plum:3"]
     (b/gather-with shop/checkout)
     spouts/drain-value
     (map :total))
;; => (2.0 1.5 3.75)

(->> ["apple:4" "kiwi:2" "pear:two"]
     (b/gather-with shop/checkout)
     spouts/drain-errors
     (map :message))
;; => ("no price for kiwi" "bad quantity in \"pear:two\"")
```

Items come last, so `gather-with` threads with `->>`. With options, the items
are no longer last, so write the call out:
`(b/gather-with step items :errors :take-first)`.

## Starting from legacy code

A legacy function wrapped with [`wrap`](wrap.md) is a step, so a batch of
legacy calls reports every failure, and each call's trace is in the logs:

```clojure
(->> [["apple:4"] ["kiwi:2"] ["pear:2"]]
     (b/gather-with (fn [lines] (wrap legacy/order-total lines)))
     spouts/drain-errors
     (map :message))
;; => ("no price for kiwi")
```

To trace inside each call without changing the legacy code, use
[`fill`](fill.md) as the step: `(b/gather-with (partial b/fill legacy/order-total) orders)`.

## In a bucket-friendly codebase

Process a batch and keep the result whole, with the logs of every item in
order:

```clojure
(->> ["apple:4" "pear:2"]
     (b/gather-with shop/checkout)
     :logs
     (map :value))
;; => ("parsed apple:4" "priced 4 x apple" "parsed pear:2" "priced 2 x pear")
```

`:errors :take-first` reports only the first failure, when the rest would be
noise:

```clojure
(->> (b/gather-with shop/checkout ["kiwi:2" "fig:1"] :errors :take-first)
     spouts/drain-errors
     (map :message))
;; => ("no price for kiwi")
```

## With other bucket functions

A [`brigade`](brigade.md) is a natural step to gather with, and
[`stir-in`](stir-in.md) summarises the batch:

```clojure
(-> (b/gather-with (b/brigade shop/checkout (b/bucketize shop/add-shipping))
                   ["apple:4" "pear:2"])
    (b/stir-in (fn [items] (reduce + (map :total items))))
    spouts/drain-value)
;; => 13.48
```

## See also

[`gather`](gather.md) · [`brigade`](brigade.md) · [index](README.md)
