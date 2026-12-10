# `with-funnels`

Funnel some targets, call a function of no arguments, then undo the
funneling, even if the function throws. Targets that were already funneled
stay funneled. Returns what the function returns.

```clojure no-run
(b/with-funnels [targets ...] (fn [] ...))
```

## Basic usage

```clojure
(b/with-funnels ['legacy.shop]
  (fn [] (legacy/unit-price "pear")))
;; => 0.75

;; nothing is left funneled afterwards
(spouts/drain-logs (b/fill legacy/unit-price "pear"))
;; => []
```

## Starting from legacy code

Look inside legacy code for one investigation, and leave the system exactly
as it was:

```clojure
(->> (b/with-funnels ['legacy.shop]
       (fn [] (b/fill legacy/order-total ["plum:1"])))
     spouts/drain-logs
     (map :value)
     (filter (fn [line] (str/starts-with? line "-->"))))
;; => ("--> legacy.shop/order-total" "--> legacy.shop/parse-line" "--> legacy.shop/line-total" "--> legacy.shop/unit-price")
```

## In a bucket-friendly codebase

In tests, scope the funneling to the test so it never leaks into others:

```clojure
(defn trace-of [targets f & args]
  (b/with-funnels targets
    (fn [] (->> (apply b/fill f args)
                spouts/drain-logs
                (map :value)))))

;; pass the var: the function value was taken before with-funnels funneled it
(trace-of [#'shop/add-shipping] #'shop/add-shipping {:total 1.0})
;; => ("--> shop/add-shipping" "args: [{:total 1.0}]" "returning: {:total 5.99}" "<-- shop/add-shipping")
```

## With other bucket functions

Any bucket code can run inside: here a whole batch through
[`gather-with`](gather-with.md) and [`fill`](fill.md):

```clojure
(b/with-funnels [#'legacy/unit-price]
  (fn [] (->> [["apple:4"] ["pear:2"]]
              (b/gather-with (partial b/fill legacy/order-total))
              spouts/drain-value)))
;; => [2.0 1.5]
```

## See also

[`funnel!`](funnel.md) · [`fill`](fill.md) · [index](README.md)
