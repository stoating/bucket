# `brigade`

`brigade` lines steps up into one step, like a bucket brigade passing a
bucket from hand to hand. You name a process once, then call it, pass it,
or run it over a batch.

## What this page calls

- `legacy/parse-line` and `legacy/line-total`: existing code. They take and
  return plain values, print as they go, and throw on bad input.
- `shop/parse-line` and `shop/price`: the same two steps written for
  bucket, logging what they did.
- `wrap`: turns a legacy function into a step (see [`wrap`](wrap.md)).
- `b/brigade`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `brigade` works

```clojure no-run
(b/brigade step-1 step-2 ...)   ; => a step: value -> bucket
```

1. **When you build it**, each step is checked to be a function. A mistake
   throws right away, not later when the brigade runs.
2. **When you call it** with a value, the first step is called on it, with
   the same safety net as [`pass`](pass.md): an exception or a non-bucket
   return becomes an error.
3. **Each following step** runs through `pass`: logs pile up in order,
   meta is merged, and once a step fails the rest are skipped, each skip
   logged as a warning.

So `((b/brigade f g h) x)` is `(-> (f x) (b/pass g) (b/pass h))`. The
brigade is itself a step, so it can go in another brigade.

## The monad underneath

`brigade` is **Kleisli composition**: joining two functions
`a -> monad b` and `b -> monad c` into one `a -> monad c`. The generic
version is `monad/>=>`, which composes two steps:

```clojure
(let [price-line (monad/>=> bucket-monad/instance shop/parse-line shop/price)]  ;; >=>: one step, parse-line then price
  (-> (price-line "pear:2")                                                     ;; run it on "pear:2": a new bucket
      (spouts/spill :out :stdout)))                                             ;; print the bucket; return its value
;; => {:sku "pear", :qty 2, :total 1.5}
;; prints:
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2, :total 1.5}

(let [price-line (b/brigade shop/parse-line shop/price)]  ;; brigade: one step, parse-line then price
  (-> (price-line "pear:2")                               ;; run it on "pear:2": a new bucket
      (spouts/spill :out :stdout)))                       ;; print the bucket; return its value
;; => {:sku "pear", :qty 2, :total 1.5}
;; prints:
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2, :total 1.5}
```

The same result. Bucket ideas that are not part of `>=>`:
- **Any number of steps**, not two.
- **The first step is protected.** `>=>` calls it directly, so an
  exception there escapes; a brigade turns it into an error like any other
  step:

```clojure
(defn broken-step [_line]
  (throw (ex-info "scale offline" {})))

((monad/>=> bucket-monad/instance broken-step shop/price) "pear:2")  ;; the first step throws, and so does this
;; throws: ExceptionInfo: scale offline

(let [price-line (b/brigade broken-step shop/price)]  ;; the same steps, as a brigade
  (-> (price-line "pear:2")                           ;; the first step throws: its exception becomes the error
      (spouts/spill :out :stdout)))                   ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped pass shop/price: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: scale offline
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: scale offline
;;   ...
;;   === Bucket Value ===
;;   nil
```

- **Skips are logged** (the warning above), and **steps are checked when
  the brigade is built**:

```clojure
(b/brigade shop/parse-line "price")  ;; a string is not a step: throws now, not when run
;; throws: ExceptionInfo: brigade: step 2 is not a function (java.lang.String); a step takes a value and returns a bucket
```

## Before: the legacy code

```clojure
(legacy/line-total (legacy/parse-line "pear:2"))
;; => 1.5
;; prints:
;;   pricing 2 x pear

(legacy/line-total (legacy/parse-line "kiwi:2"))
;; throws: ExceptionInfo: no price for kiwi
;; prints:
;;   pricing 2 x kiwi
```

## After: with `brigade`

Wrap the legacy functions as steps and line them up. Each wrapped call is
traced in the logs:

```clojure
(def price-legacy-line
  (b/brigade (wrap legacy/parse-line)    ;; step 1: parse-line, traced
             (wrap legacy/line-total)))  ;; step 2: line-total, traced

(-> (price-legacy-line "pear:2")  ;; run both steps: one bucket, both traces
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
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

(-> (price-legacy-line "kiwi:2")  ;; line-total throws: the exception becomes the error
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["kiwi:2"]
;;   ... INFO    :    returning: {:sku "kiwi", :qty 2}
;;   ... INFO    :<-- legacy.shop/parse-line
;;   ... INFO    :--> legacy.shop/line-total
;;   ... INFO    :    args: [{:sku "kiwi", :qty 2}]
;;   ... INFO    :    pricing 2 x kiwi
;;   ... INFO    :<-- legacy.shop/line-total
;;   error 1/1 (thrown): ExceptionInfo: no price for kiwi
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...
;;   === Bucket Value ===
;;   nil
```

## In code written for bucket

`shop/checkout` is `(b/brigade shop/parse-line shop/price)`. Brigades nest,
so a bigger process can build on it:

```clojure
(defn ship [item]
  (-> (b/grab (assoc item :shipped true))        ;; a new bucket holding the shipped item
      (log/info (str "shipped " (:sku item)))))  ;; with a log line

(def fulfil (b/brigade shop/checkout ship))  ;; a brigade inside a brigade

(-> (fulfil "apple:4")            ;; parse, price, ship: one bucket
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => {:sku "apple", :qty 4, :total 2.0, :shipped true}
;; prints:
;;   ... INFO    :parsed apple:4
;;   ... INFO    :priced 4 x apple
;;   ... INFO    :shipped apple
;;   === Bucket Value ===
;;   {:sku "apple", :qty 4, :total 2.0, :shipped true}

(-> (fulfil "kiwi:2")             ;; price fails: ship is skipped, with a warning
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed kiwi:2
;;   ... WARNING :skipped pass docs.page.brigade/ship: the bucket has 1 error
;;   error 1/1 (reported): no price for kiwi
;;   === Bucket Value ===
;;   nil
```

## See also

[`pass`](pass.md) · [`gather-with`](gather-with.md) runs a brigade over a
batch · [index](README.md)
