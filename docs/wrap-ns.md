# `wrap-ns`

`wrap-ns` wraps every function of a namespace at once. It gives you a map
from each function's name to the function [wrapped](wrap.md): a step that
takes plain values or buckets and returns a traced bucket. The namespace
itself is left alone, so the code already using it keeps working.

## What this page calls

- `legacy/parse-line`, `legacy/line-total`, `legacy/order-total`: existing
  code. They take and return plain values, print as they go, and throw on
  bad input. `order-total` calls the other two.
- `wrap-ns`: the function this page is about.
- `b/grab`, `b/pass`: put a value in a bucket, and run a step on its
  contents (see [`pass`](pass.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `wrap-ns` works

```clojure no-run
(wrap-ns 'my.ns)          ; {:f (wrap #'my.ns/f), :g (wrap #'my.ns/g), ...}
(wrap-ns opts 'my.ns)     ; options as for wrap, used for every function
```

1. **Find the functions**: the public vars of the namespace that hold a
   plain function. Macros, multimethods and values are left out. The
   namespace must already be loaded.
2. **Wrap each one** with [`wrap`](wrap.md), named after its var
   (`legacy.shop/parse-line`). The step calls through the var, so a
   function that is redefined, or [funneled](funnel.md), later is the one
   that runs.
3. **Return a map** from each function's name, as a keyword
   (`:parse-line`), to its step, sorted by name.

Nothing in the namespace changes. Its functions keep calling each other
with plain values: `order-total` still gets a map back from `parse-line`,
not a bucket. Only code that takes a step from the map gets buckets.

## The monad underneath

Doing this for a whole namespace isn't specific to buckets either:
`instrument/instrument-ns`, from
[src/monad/instrument.clj](../src/monad/instrument.clj), takes any monad
instance and a way to make one function monadic. Given `instrument/traced`
and the Bucket monad, it makes the same steps:

```clojure
(def traced-shop (instrument/instrument-ns bucket-monad/instance 'legacy.shop instrument/traced))  ;; traced: each function of legacy.shop

(keys traced-shop)
;; => (:line-total :order-total :parse-line :unit-price)

(-> ((:parse-line traced-shop) "pear:2")  ;; call parse-line: a new bucket, one log entry per event
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; => {:sku "pear", :qty 2}
;; prints:
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :args: ["pear:2"]
;;   ... INFO    :returning: {:sku "pear", :qty 2}
;;   ... INFO    :<-- legacy.shop/parse-line
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2}
```

Bucket ideas that are not part of `instrument-ns`: the steps are
[`wrap`](wrap.md)'s, so their logs are laid out and indented, secrets are
redacted, they take buckets as well as plain values, and they call through
the var.

## Before: the legacy code

```clojure
(-> "pear:2"
    legacy/parse-line
    legacy/line-total)
;; => 1.5
;; prints:
;;   pricing 2 x pear

(-> "pear:two"
    legacy/parse-line
    legacy/line-total)
;; throws: ExceptionInfo: bad quantity in "pear:two"
```

## After: with `wrap-ns`

Wrap the namespace once, then use its steps in a bucket chain:

```clojure
(def legacy-steps (wrap-ns 'legacy.shop))  ;; every function of legacy.shop, as a step

(keys legacy-steps)
;; => (:line-total :order-total :parse-line :unit-price)

(-> (b/grab "pear:2")                    ;; a new bucket holding "pear:2"
    (b/pass (:parse-line legacy-steps))  ;; run parse-line on the contents, traced; pour its result and trace in
    (b/pass (:line-total legacy-steps))  ;; run line-total on the contents, traced; pour its result and trace in
    (spouts/spill :out :stdout))         ;; print the bucket; return its value
;; => 1.5
;; prints:
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["pear:2"]
;;   ... INFO    :    returning: {:sku "pear", :qty 2}
;;   ... INFO    :<-- legacy.shop/parse-line
;;   ... INFO    :--> legacy.shop/line-total
;;   ... INFO    :    args: [{:sku "pear", :qty 2}]
;;   ... INFO    :    pricing 2 x pear
;;   ... INFO    :    returning: 1.5
;;   ... INFO    :<-- legacy.shop/line-total
;;   === Bucket Value ===
;;   1.5

(-> (b/grab "pear:two")                  ;; a new bucket holding "pear:two"
    (b/pass (:parse-line legacy-steps))  ;; run parse-line on the contents: it throws; the exception is poured in as the error
    (b/pass (:line-total legacy-steps))  ;; failed: skipped, with a warning
    (spouts/spill :out :stdout))         ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["pear:two"]
;;   ... INFO    :<-- legacy.shop/parse-line
;;   ... WARNING :skipped pass legacy.shop/line-total: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: bad quantity in "pear:two"
;;     ex-data: {:line "pear:two"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: bad quantity in "pear:two"
;;   ...
;;   === Bucket Value ===
;;   nil
```

The legacy code calling itself is unchanged:

```clojure
(legacy/order-total ["pear:2"])
;; => 1.5
;; prints:
;;   pricing 2 x pear
```

Options apply to every step. For a shorter trace, leave out the arguments
and return values:

```clojure
(def quiet-steps (wrap-ns {:log-args? false :log-return? false} 'legacy.shop))  ;; the same steps, logging less

(-> (b/grab "pear:2")                   ;; a new bucket holding "pear:2"
    (b/pass (:parse-line quiet-steps))  ;; run parse-line on the contents, traced; pour its result and trace in
    (b/pass (:line-total quiet-steps))  ;; run line-total on the contents, traced; pour its result and trace in
    (spouts/spill :out :stdout))        ;; print the bucket; return its value
;; => 1.5
;; prints:
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :<-- legacy.shop/parse-line
;;   ... INFO    :--> legacy.shop/line-total
;;   ... INFO    :    pricing 2 x pear
;;   ... INFO    :<-- legacy.shop/line-total
;;   === Bucket Value ===
;;   1.5
```

## See also

[`wrap`](wrap.md) (one function) · [`funnel!`](funnel.md) and
[`fill`](fill.md) (trace the calls between functions without changing
them) · [index](README.md)
