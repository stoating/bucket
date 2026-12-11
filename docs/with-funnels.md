# `with-funnels`

`with-funnels` funnels some functions for the length of one call, then
undoes it, even if the call throws. Use it to look inside code for one
investigation, or one test, and leave everything as it was.

## What this page calls

- `legacy/order-total`, `legacy/unit-price`: existing code. `order-total`
  prices each line with `unit-price`, printing as it goes.
- `b/with-funnels`: the function this page is about.
- `b/fill`: calls a function and records the funneled calls it makes (see
  [`fill`](fill.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `with-funnels` works

```clojure no-run
(b/with-funnels [targets ...] (fn [] ...))
```

1. **Funnel the targets** (vars or namespaces, as for
   [`funnel!`](funnel.md)), remembering which were newly funneled.
2. **Call the function** of no arguments.
3. **Unfunnel** what step 1 funneled, in a `finally`, so it happens even
   when the function throws. Targets that were already funneled stay
   funneled.
4. **Return** what the function returned.

## Before: the legacy code

```clojure
(legacy/order-total ["plum:1"])
;; => 1.25
;; prints:
;;   pricing 1 x plum
```

## After: with `with-funnels`

```clojure
(b/with-funnels ['legacy.shop]                  ;; funnel legacy.shop while this runs
  (fn []
    (-> (b/fill legacy/order-total ["plum:1"])  ;; call order-total: a new bucket with every funneled call
        (spouts/spill :out :stdout))))          ;; print the bucket; return its value
;; => 1.25
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["plum:1"]]
;;   ... INFO    :    --> legacy.shop/parse-line
;;   ... INFO    :        args: ["plum:1"]
;;   ... INFO    :        returning: {:sku "plum", :qty 1}
;;   ... INFO    :    <-- legacy.shop/parse-line (legacy.shop/order-total)
;;   ... INFO    :    --> legacy.shop/line-total
;;   ... INFO    :        args: [{:sku "plum", :qty 1}]
;;   ... INFO    :        pricing 1 x plum
;;   ... INFO    :        --> legacy.shop/unit-price
;;   ... INFO    :            args: ["plum"]
;;   ... INFO    :            returning: 1.25
;;   ... INFO    :        <-- legacy.shop/unit-price (legacy.shop/line-total)
;;   ... INFO    :        returning: 1.25
;;   ... INFO    :    <-- legacy.shop/line-total (legacy.shop/order-total)
;;   ... INFO    :    returning: 1.25
;;   ... INFO    :<-- legacy.shop/order-total
;;   === Bucket Value ===
;;   1.25
```

Afterwards nothing is funneled, so a `fill` records only the value and the
printed output:

```clojure
(-> (b/fill legacy/order-total ["plum:1"])  ;; nothing funneled now: only the value and output
    (spouts/spill :out :stdout))            ;; print the bucket; return its value
;; => 1.25
;; prints:
;;   ... INFO    :pricing 1 x plum
;;   === Bucket Value ===
;;   1.25
```

## In code written for bucket

In tests, scope the funneling to the test so it never leaks into other
tests:

```clojure
(defn traced [targets f & args]
  (b/with-funnels targets            ;; funnel the targets while this runs
    (fn [] (apply b/fill f args))))  ;; call f: a new bucket with every funneled call

(-> (traced [#'legacy/unit-price] legacy/order-total ["apple:4" "pear:2"])  ;; only unit-price is recorded
    (spouts/spill :out :stdout))                                            ;; print the bucket; return its value
;; => 3.5
;; prints:
;;   ... INFO    :pricing 4 x apple
;;   ... INFO    :--> legacy.shop/unit-price
;;   ... INFO    :    args: ["apple"]
;;   ... INFO    :    returning: 0.5
;;   ... INFO    :<-- legacy.shop/unit-price
;;   ... INFO    :pricing 2 x pear
;;   ... INFO    :--> legacy.shop/unit-price
;;   ... INFO    :    args: ["pear"]
;;   ... INFO    :    returning: 0.75
;;   ... INFO    :<-- legacy.shop/unit-price
;;   === Bucket Value ===
;;   3.5
```

## See also

[`funnel!`](funnel.md) · [`fill`](fill.md) · [index](README.md)
