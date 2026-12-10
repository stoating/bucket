# `fill`

Call a function and fill a bucket with what happened: its return value (or
the exception that escaped it, as an error), everything it printed, and every
call it made to a [funneled](funnel.md) function. Unlike [`wrap`](wrap.md),
nothing about the code changes: funneled functions still return plain values
and throw as before.

```clojure no-run
(b/fill f arg ...)
(b/fill {:name "nightly"} f arg ...)   ; options first
(b/fill (fn [] ...))                   ; a block of code
(partial b/fill f)                     ; a step
```

Pass the function and its arguments, not the result of calling it:
`(b/fill (f x))` has already run `f` before `fill` sees it.

## Basic usage

```clojure
(spouts/drain-value (b/fill + 1 2))
;; => 3

(map :message (spouts/drain-errors (b/fill / 1 0)))
;; => ("Divide by zero")

;; printed output is captured, even with nothing funneled
(->> (b/fill (fn [] (println "working") :done))
     spouts/drain-logs
     (map :value))
;; => ("working")
```

## Starting from legacy code

Funnel the legacy namespace, then fill: you get the whole call tree with
arguments and results, and the legacy code doesn't know:

```clojure
(b/funnel! 'legacy.shop)

(->> (b/fill legacy/line-total {:sku "pear" :qty 2})
     spouts/drain-logs
     (map (fn [entry] (str (apply str (repeat (:indent entry) " ")) (:value entry)))))
;; => ("--> legacy.shop/line-total" "    args: [{:sku \"pear\", :qty 2}]" "    pricing 2 x pear" "    --> legacy.shop/unit-price" "        args: [\"pear\"]" "        returning: 0.75" "    <-- legacy.shop/unit-price (legacy.shop/line-total)" "    returning: 1.5" "<-- legacy.shop/line-total")
```

When it throws, the trace shows how far it got:

```clojure
(let [bucket (b/fill legacy/order-total ["apple:4" "kiwi:2"])]
  [(map :message (spouts/drain-errors bucket))
   (->> (spouts/drain-logs bucket)
        (map :value)
        (filter (fn [line] (str/starts-with? line "pricing"))))])
;; => [("no price for kiwi") ("pricing 4 x apple" "pricing 2 x kiwi")]

(b/unfunnel!)
```

## In a bucket-friendly codebase

`(partial b/fill f)` is a step, so legacy code can sit in the middle of a
new pipeline while it's replaced piece by piece:

```clojure
(b/funnel! 'legacy.shop)

(-> (b/grab {:sku "plum" :qty 2})
    (b/pass (partial b/fill legacy/line-total))     ; old code
    (b/stir-in (fn [total] {:total total}))
    (b/stir-in shop/add-shipping)                   ; new code
    spouts/drain-value)
;; => {:total 7.49}

(b/unfunnel!)
```

## With other bucket functions

Name the bucket and give it meta, then gather a batch of legacy calls and
report every failure:

```clojure
(b/funnel! 'legacy.shop)

(let [orders [["apple:4"] ["kiwi:2"] ["pear:x"]]
      batch (b/gather-with (partial b/fill {:meta {:source :legacy}} legacy/order-total) orders)]
  [(spouts/drain-meta batch) (map :message (spouts/drain-errors batch))])
;; => [{:source :legacy} ("no price for kiwi" "bad quantity in \"pear:x\"")]

(b/unfunnel!)
```

## See also

[`funnel!`](funnel.md) · [`with-funnels`](with-funnels.md) ·
[`wrap`](wrap.md) · [index](README.md)
