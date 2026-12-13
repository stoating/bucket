# `fill`

`fill` calls a function and fills a bucket with what happened inside it:
its return value (or the exception that escaped it), everything it
printed, and every call it made to a [funneled](funnel.md) function. The
code being traced doesn't change at all.

## What this page calls

- `legacy/order-total`, `legacy/line-total`: existing code. `order-total`
  calls `parse-line` and `line-total`, which calls `unit-price`. They
  print as they go and throw on bad input.
- `shop/add-shipping`: a plain function written for bucket.
- `b/funnel!`, `b/unfunnel!`: choose which functions `fill` records (see
  [`funnel!`](funnel.md)).
- `b/fill`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `fill` works

```clojure no-run
(b/fill f arg ...)
(b/fill {:name "nightly"} f arg ...)   ; options first
(b/fill (fn [] ...))                   ; a block of code
(partial b/fill f)                     ; a step
```

1. **Start a trace** for this call only, and capture what is printed.
2. **Call `(f arg ...)`.** Each time a funneled function is called inside,
   it records `--> name`, its `args:`, what it prints, `returning: ...`
   and `<-- name (caller)`, indented by how deep the call is. Exceptions
   pass through the code exactly as before, so its own `try`/`catch` still
   works; the trace records where they were thrown.
3. **Build the bucket**: the value `f` returned, or, if an exception
   escaped `f`, that exception as the error; the trace as the logs.

Pass the function and its arguments, not the result of calling it:
`(b/fill (f x))` has already run `f` before `fill` sees it.

[`wrap`](wrap.md) records one call and changes the function into one that
returns a bucket. `fill` leaves every function as it is and records the
calls between them.

## Before: the legacy code

```clojure
(legacy/order-total ["apple:4" "kiwi:2"])
;; throws: ExceptionInfo: no price for kiwi
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x kiwi
```

The exception says what went wrong, but not how the code got there.

## After: with `fill`

Funnel the legacy namespace, then fill. You get the whole call tree with
arguments and results:

```clojure
(b/funnel! 'legacy.shop)  ;; record calls to legacy.shop's functions, inside fill

(-> (b/fill legacy/order-total ["apple:4" "pear:2"])  ;; call order-total: a new bucket with every funneled call
    (spouts/spill :out :stdout))                      ;; print the bucket; return its value
;; => 3.5
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:4" "pear:2"]]
;;   ... INFO    :    --> legacy.shop/parse-line
;;   ... INFO    :        args: ["apple:4"]
;;   ... INFO    :        returning: {:sku "apple", :qty 4}
;;   ... INFO    :    <-- legacy.shop/parse-line (legacy.shop/order-total)
;;   ... INFO    :    --> legacy.shop/parse-line
;;   ... INFO    :        args: ["pear:2"]
;;   ... INFO    :        returning: {:sku "pear", :qty 2}
;;   ... INFO    :    <-- legacy.shop/parse-line (legacy.shop/order-total)
;;   ... INFO    :    --> legacy.shop/line-total
;;   ... INFO    :        args: [{:sku "apple", :qty 4}]
;;   ... INFO    :        pricing 4 x apple
;;   ... INFO    :        --> legacy.shop/unit-price
;;   ... INFO    :            args: ["apple"]
;;   ... INFO    :            returning: 0.5
;;   ... INFO    :        <-- legacy.shop/unit-price (legacy.shop/line-total)
;;   ... INFO    :        returning: 2.0
;;   ... INFO    :    <-- legacy.shop/line-total (legacy.shop/order-total)
;;   ... INFO    :    --> legacy.shop/line-total
;;   ... INFO    :        args: [{:sku "pear", :qty 2}]
;;   ... INFO    :        pricing 2 x pear
;;   ... INFO    :        --> legacy.shop/unit-price
;;   ... INFO    :            args: ["pear"]
;;   ... INFO    :            returning: 0.75
;;   ... INFO    :        <-- legacy.shop/unit-price (legacy.shop/line-total)
;;   ... INFO    :        returning: 1.5
;;   ... INFO    :    <-- legacy.shop/line-total (legacy.shop/order-total)
;;   ... INFO    :    returning: 3.5
;;   ... INFO    :<-- legacy.shop/order-total
;;   === Bucket Value ===
;;   3.5
```

When it throws, the trace shows how far it got, and which calls the
exception passed through on its way out:

```clojure
(-> (b/fill legacy/order-total ["apple:4" "kiwi:2"])  ;; it throws: the trace up to the throw, and the error
    (spouts/spill :out :stdout))                      ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:4" "kiwi:2"]]
;;   ... INFO    :    --> legacy.shop/parse-line
;;   ... INFO    :        args: ["apple:4"]
;;   ... INFO    :        returning: {:sku "apple", :qty 4}
;;   ... INFO    :    <-- legacy.shop/parse-line (legacy.shop/order-total)
;;   ... INFO    :    --> legacy.shop/parse-line
;;   ... INFO    :        args: ["kiwi:2"]
;;   ... INFO    :        returning: {:sku "kiwi", :qty 2}
;;   ... INFO    :    <-- legacy.shop/parse-line (legacy.shop/order-total)
;;   ... INFO    :    --> legacy.shop/line-total
;;   ... INFO    :        args: [{:sku "apple", :qty 4}]
;;   ... INFO    :        pricing 4 x apple
;;   ... INFO    :        --> legacy.shop/unit-price
;;   ... INFO    :            args: ["apple"]
;;   ... INFO    :            returning: 0.5
;;   ... INFO    :        <-- legacy.shop/unit-price (legacy.shop/line-total)
;;   ... INFO    :        returning: 2.0
;;   ... INFO    :    <-- legacy.shop/line-total (legacy.shop/order-total)
;;   ... INFO    :    --> legacy.shop/line-total
;;   ... INFO    :        args: [{:sku "kiwi", :qty 2}]
;;   ... INFO    :        pricing 2 x kiwi
;;   ... INFO    :        --> legacy.shop/unit-price
;;   ... INFO    :            args: ["kiwi"]
;;   ... ERROR   :            threw ExceptionInfo: no price for kiwi
;;   ... INFO    :        <-- legacy.shop/unit-price (legacy.shop/line-total, threw)
;;   ... INFO    :    <-- legacy.shop/line-total (legacy.shop/order-total, threw)
;;   ... INFO    :<-- legacy.shop/order-total (threw)
;;   error 1/1 (thrown): ExceptionInfo: no price for kiwi
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...
;;   === Bucket Value ===
;;   nil

(b/unfunnel!)  ;; stop recording
```

## In code written for bucket

`(partial b/fill f)` is a step, so legacy code can sit in the middle of a
new pipeline while it is replaced piece by piece:

```clojure
(b/funnel! 'legacy.shop)  ;; record calls to legacy.shop's functions, inside fill

(-> (b/grab {:sku "plum" :qty 2})                ;; a new bucket holding a parsed line
    (b/pass (partial b/fill legacy/line-total))  ;; run the old code on the contents, traced; pour its result and trace in
    (b/stir-in (fn [total] {:total total}))      ;; run the fn on the contents; put the result back in: {:total 2.5}
    (b/stir-in shop/add-shipping)                ;; run add-shipping (new code) on the contents; put the result back in
    (spouts/spill :out :stdout))                 ;; print the bucket; return its value
;; => {:total 7.49}
;; prints:
;;   ... INFO    :--> legacy.shop/line-total
;;   ... INFO    :    args: [{:sku "plum", :qty 2}]
;;   ... INFO    :    pricing 2 x plum
;;   ... INFO    :    --> legacy.shop/unit-price
;;   ... INFO    :        args: ["plum"]
;;   ... INFO    :        returning: 1.25
;;   ... INFO    :    <-- legacy.shop/unit-price (legacy.shop/line-total)
;;   ... INFO    :    returning: 2.5
;;   ... INFO    :<-- legacy.shop/line-total
;;   === Bucket Value ===
;;   {:total 7.49}

(b/unfunnel!)  ;; stop recording
```

## See also

[`funnel!`](funnel.md) · [`with-funnels`](with-funnels.md) ·
[`wrap`](wrap.md) · [index](README.md)
