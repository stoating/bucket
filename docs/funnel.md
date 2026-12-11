# `funnel!`, `unfunnel!`

`funnel!` prepares functions so that [`fill`](fill.md) can record their
calls. Funneled functions keep their contract exactly: same arguments,
same return values, same exceptions. Outside `fill`, nothing is recorded.
`unfunnel!` puts the originals back.

## What this page calls

- `legacy/order-total`: existing code. It calls `parse-line` and
  `line-total`, which calls `unit-price`, printing each line it prices.
- `b/funnel!`, `b/unfunnel!`: the functions this page is about.
- `b/fill`: calls a function and records the funneled calls it makes (see
  [`fill`](fill.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `funnel!` works

```clojure no-run
(b/funnel! 'my.ns)              ; every function of a namespace
(b/funnel! #'my.ns/f #'my.ns/g) ; some vars
(b/unfunnel! 'my.ns)            ; undo for these targets
(b/unfunnel!)                   ; undo everything
```

1. **Find the vars**: a namespace means all its plain functions; macros,
   multimethods and protocol methods are skipped. Bucket's own namespaces
   and `clojure.*` can't be funneled (named directly, they throw).
2. **Replace each var's function** with one that checks: is a `fill`
   running? If not, it calls the original. If so, it records the call
   around the original. The original is remembered for `unfunnel!`.
3. **Return the vars** newly funneled.

Funneling is global, like any var change: every thread sees it. Only
calls through the var are seen, not inlined functions or code compiled
with direct linking. For a funnel that undoes itself, use
[`with-funnels`](with-funnels.md).

## Before: the legacy code

Without funneling, `fill` sees only the value and the printed output:

```clojure
(-> (b/fill legacy/order-total ["pear:2"])  ;; call order-total: a new bucket with the funneled calls it made
    (spouts/spill :out :stdout))            ;; print the bucket; return its value
;; => 1.5
;; prints:
;;   ... INFO    :pricing 2 x pear
;;   === Bucket Value ===
;;   1.5
```

## After: with `funnel!`

Funnel the namespace once, at startup or in the REPL. Calls outside `fill`
behave exactly as before:

```clojure
(map str (b/funnel! 'legacy.shop))  ;; funnel the namespace; the vars it funneled
;; => ("#'legacy.shop/order-total" "#'legacy.shop/parse-line" "#'legacy.shop/line-total" "#'legacy.shop/unit-price")

(legacy/order-total ["pear:2"])
;; => 1.5
;; prints:
;;   pricing 2 x pear
```

Inside `fill`, every call between them is recorded:

```clojure
(-> (b/fill legacy/order-total ["pear:2"])  ;; call order-total: a new bucket with the funneled calls it made
    (spouts/spill :out :stdout))            ;; print the bucket; return its value
;; => 1.5
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["pear:2"]]
;;   ... INFO    :    --> legacy.shop/parse-line
;;   ... INFO    :        args: ["pear:2"]
;;   ... INFO    :        returning: {:sku "pear", :qty 2}
;;   ... INFO    :    <-- legacy.shop/parse-line (legacy.shop/order-total)
;;   ... INFO    :    --> legacy.shop/line-total
;;   ... INFO    :        args: [{:sku "pear", :qty 2}]
;;   ... INFO    :        pricing 2 x pear
;;   ... INFO    :        --> legacy.shop/unit-price
;;   ... INFO    :            args: ["pear"]
;;   ... INFO    :            returning: 0.75
;;   ... INFO    :        <-- legacy.shop/unit-price (legacy.shop/line-total)
;;   ... INFO    :        returning: 1.5
;;   ... INFO    :    <-- legacy.shop/line-total (legacy.shop/order-total)
;;   ... INFO    :    returning: 1.5
;;   ... INFO    :<-- legacy.shop/order-total
;;   === Bucket Value ===
;;   1.5
```

Funnel just the functions you care about to keep the trace short:

```clojure
(b/unfunnel!)                    ;; undo everything
(b/funnel! #'legacy/unit-price)  ;; funnel one function

(-> (b/fill legacy/order-total ["pear:2"])  ;; call order-total: a new bucket with the funneled calls it made
    (spouts/spill :out :stdout))            ;; print the bucket; return its value
;; => 1.5
;; prints:
;;   ... INFO    :pricing 2 x pear
;;   ... INFO    :--> legacy.shop/unit-price
;;   ... INFO    :    args: ["pear"]
;;   ... INFO    :    returning: 0.75
;;   ... INFO    :<-- legacy.shop/unit-price
;;   === Bucket Value ===
;;   1.5

(map str (b/unfunnel!))  ;; undo everything; the vars it restored
;; => ("#'legacy.shop/unit-price")
```

## See also

[`fill`](fill.md) · [`with-funnels`](with-funnels.md) · [`wrap`](wrap.md) ·
[index](README.md)
