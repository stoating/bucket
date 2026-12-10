# `funnel!`, `unfunnel!`

`funnel!` prepares vars or whole namespaces so that their calls are recorded
inside [`fill`](fill.md). Funneled functions keep their contract exactly:
same arguments, same return values, same exceptions; outside `fill` nothing
is recorded. `unfunnel!` restores the originals.

```clojure no-run
(b/funnel! 'my.ns)              ; every function of a namespace
(b/funnel! #'my.ns/f #'my.ns/g) ; some vars
(b/unfunnel! 'my.ns)            ; undo for these targets
(b/unfunnel!)                   ; undo everything
```

## Basic usage

```clojure
(count (b/funnel! 'legacy.shop))   ; returns the vars newly funneled
;; => 4

;; behaviour is unchanged outside fill
(legacy/order-total ["apple:4"])
;; => 2.0

(count (b/unfunnel!))
;; => 4
```

A target that can't be funneled throws when named directly (macros,
multimethods, bucket's own and clojure.core's functions):

```clojure
(try (b/funnel! #'clojure.core/inc)
     (catch Exception e (some? (ex-message e))))
;; => true
```

## Starting from legacy code

Funnel the legacy namespace once, e.g. at startup or in the REPL, and every
`fill` from then on shows the calls between its functions:

```clojure
(b/funnel! 'legacy.shop)

(->> (b/fill legacy/order-total ["pear:2"])
     spouts/drain-logs
     (map :value)
     (filter (fn [line] (str/starts-with? line "-->"))))
;; => ("--> legacy.shop/order-total" "--> legacy.shop/parse-line" "--> legacy.shop/line-total" "--> legacy.shop/unit-price")
```

Funnel just the vars you care about to keep the trace short:

```clojure
(b/unfunnel!)
(b/funnel! #'legacy/unit-price)

(->> (b/fill legacy/order-total ["pear:2"])
     spouts/drain-logs
     (map :value)
     (filter (fn [line] (str/starts-with? line "-->"))))
;; => ("--> legacy.shop/unit-price")

(b/unfunnel!)
```

## In a bucket-friendly codebase

Code written for bucket logs on its own, so funneling is mostly for the code
around it: helpers and dependencies whose calls you want to see while
debugging, without adding log lines to them. Funnel, investigate, unfunnel:

```clojure
(b/funnel! #'shop/add-shipping)

(->> (b/fill (fn [] (shop/add-shipping {:total 1.0})))
     spouts/drain-logs
     (map :value))
;; => ("--> shop/add-shipping" "args: [{:total 1.0}]" "returning: {:total 5.99}" "<-- shop/add-shipping")

(b/unfunnel! #'shop/add-shipping)
```

Funneling is global (every thread sees it); for a scoped version use
[`with-funnels`](with-funnels.md).

## With other bucket functions

`funnel!` only prepares; [`fill`](fill.md) collects, and its bucket goes on
with [`pass`](pass.md), [`gather-with`](gather-with.md) and
[`spill`](spill.md):

```clojure
(b/funnel! 'legacy.shop)

(->> [["apple:4"] ["kiwi:2"]]
     (b/gather-with (partial b/fill legacy/order-total))
     spouts/drain-errors
     (map :message))
;; => ("no price for kiwi")

(b/unfunnel!)
```

## See also

[`fill`](fill.md) · [`with-funnels`](with-funnels.md) · [`wrap`](wrap.md) ·
[index](README.md)
