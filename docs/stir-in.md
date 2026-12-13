# `stir-in`

`stir-in` applies a plain function to the value inside a bucket. The
function knows nothing about buckets: it takes a value and returns a value.

## What this page calls

- `legacy/parse-line` and `legacy/line-total`: existing code. They take and
  return plain values, print as they go, and throw on bad input.
- `shop/checkout`: a step written for bucket that parses and prices a line.
- `shop/add-shipping`: a plain function that adds 4.99 to a line's total.
- `b/grab`: puts the first value in a bucket (see [`grab`](grab.md)).
- `b/stir-in`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `stir-in` works

```clojure no-run
(b/stir-in bucket f)
```

1. **Did the bucket already fail?** Then `f` is not called. The bucket is
   returned with a `:warning` log line naming `f`:
   `skipped stir-in legacy.shop/line-total: the bucket has 1 error`.
2. **Run `f` on the contents**, with a safety net: if it throws, the
   exception becomes the bucket's error and the value becomes `nil`.
3. **Put the result back in** as the new value. Logs, meta, id and name
   stay: it is the same bucket, with new contents.

Compare [`pass`](pass.md): a step returns a bucket of its own, and `pass`
pours that whole bucket (value, logs, errors) into yours. `stir-in`'s
function returns a plain value, so only the contents change.

`stir-in` adds no log lines of its own, and doesn't capture what `f`
prints: that still goes to the console. Use [`wrap`](wrap.md) to record the
call and its output in the logs.

## The monad underneath

`stir-in` is the functor operation **fmap**: apply a plain function inside
the monad. In [src/monad.clj](../src/monad.clj) it is derived from bind and
pure: `(bind m mv (fn [x] (pure m (f x))))`. The generic version is
`monad/fmap`, which takes the instance first and the bucket last:

```clojure
(let [fruit (b/grab "pear")                                             ;; a new bucket holding "pear"
      shouted (monad/fmap bucket-monad/instance str/upper-case fruit)]  ;; fmap: run upper-case on the contents; put the result back in
  (spouts/spill shouted :out :stdout))                                  ;; print the bucket; return its value
;; => "PEAR"
;; prints:
;;   === Bucket Value ===
;;   "PEAR"

(-> (b/grab "pear")               ;; a new bucket holding "pear"
    (b/stir-in str/upper-case)    ;; run upper-case on the contents; put the result back in
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => "PEAR"
;; prints:
;;   === Bucket Value ===
;;   "PEAR"
```

The same on a success. On a failed bucket:

```clojure
(let [no-fruit (b/grab nil :errors ["no fruit"])                           ;; a new failed bucket
      shouted (monad/fmap bucket-monad/instance str/upper-case no-fruit)]  ;; failed: skipped, bucket unchanged
  (spouts/spill shouted :out :stdout))                                     ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (reported): no fruit
;;   === Bucket Value ===
;;   nil

(-> (b/grab nil :errors ["no fruit"])  ;; a new failed bucket
    (b/stir-in str/upper-case)         ;; failed: skipped, with a warning
    (spouts/spill :out :stdout))       ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped stir-in clojure.string/upper-case: the bucket has 1 error
;;   error 1/1 (reported): no fruit
;;   === Bucket Value ===
;;   nil
```

Bucket ideas that are not part of fmap:
- **A skipped function is logged**, by name, so the logs show what never
  ran. The generic fmap skips silently, as the functor laws require.
- **The bucket comes first**, so `stir-in` threads with `->` next to
  [`pass`](pass.md). `monad/fmap` takes the function before the value, as
  in Haskell.
- Both turn an exception into an error: that comes from the Bucket
  instance's bind, which fmap is built on.

## Before: the legacy code

```clojure
(legacy/line-total (legacy/parse-line "apple:4"))
;; => 2.0
;; prints:
;;   pricing 4 x apple

(legacy/line-total (legacy/parse-line "kiwi:2"))
;; throws: ExceptionInfo: no price for kiwi
;; prints:
;;   pricing 2 x kiwi
```

## After: with `stir-in`

`stir-in` is the lightest way to run legacy functions on a bucket's value:
no tracing, just the safety net:

```clojure
(-> (b/grab "apple:4")             ;; a new bucket holding "apple:4"
    (b/stir-in legacy/parse-line)  ;; run parse-line on the contents; put the result back in
    (b/stir-in legacy/line-total)  ;; run line-total on the contents (it prints to the console); put the result back in
    (spouts/spill :out :stdout))   ;; print the bucket; return its value
;; => 2.0
;; prints:
;;   pricing 4 x apple
;;   === Bucket Value ===
;;   2.0
```

`pricing 4 x apple` was printed by the legacy code as it ran. It is not in
the bucket's logs, which are empty. When the legacy code throws:

```clojure
(-> (b/grab "kiwi:2")              ;; a new bucket holding "kiwi:2"
    (b/stir-in legacy/parse-line)  ;; run parse-line on the contents; put the result back in
    (b/stir-in legacy/line-total)  ;; run line-total on the contents: it throws; the exception becomes the error
    (b/stir-in shop/add-shipping)  ;; failed: skipped, with a warning
    (spouts/spill :out :stdout))   ;; print the bucket; return its value
;; => nil
;; prints:
;;   pricing 2 x kiwi
;;   ... WARNING :skipped stir-in shop/add-shipping: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: no price for kiwi
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...
;;   === Bucket Value ===
;;   nil
```

The exception became the error, and the function after it was skipped
with a warning.

## In code written for bucket

Not every function needs to return a bucket. Keep small transformations
plain and stir them in between steps:

```clojure
(-> (b/grab "pear:2")              ;; a new bucket holding "pear:2"
    (b/pass shop/checkout)         ;; run checkout (a step) on the contents; pour its result and logs in
    (b/stir-in shop/add-shipping)  ;; run add-shipping (a plain function) on the contents; put the result back in
    (spouts/spill :out :stdout))   ;; print the bucket; return its value
;; => {:sku "pear", :qty 2, :total 6.49}
;; prints:
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2, :total 6.49}
```

## See also

[`pass`](pass.md) for steps that return buckets ·
[`bucketize`](bucketize.md) for functions of several buckets ·
[index](README.md)
