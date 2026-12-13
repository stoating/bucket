# `bucketize`

`bucketize` turns a plain function of any number of arguments into one
that takes buckets and returns a bucket. The function itself doesn't
change.

## What this page calls

- `legacy/line-total`: existing code. It prices a parsed line like
  `{:sku "pear" :qty 2}`, prints what it prices, and throws for a fruit it
  has no price for.
- `shop/checkout`, `shop/parse-line`: steps written for bucket, logging
  what they did.
- `b/bucketize`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `bucketize` works

```clojure no-run
(b/bucketize f)
(b/bucketize f :meta :merge :grab-args :auto :unmark-args :auto :fn-name "..." :log-skip? true)
```

`(b/bucketize f)` returns a new function. Calling it with arguments does
this:

1. **Make every argument a bucket.** Plain values are grabbed
   (`:grab-args :auto`); `:never` insists on buckets, `:always` grabs
   buckets too, so `f` receives them as values.
2. **Combine the argument buckets** into one: the result continues the
   *first* argument (same id and name), every argument's logs and errors
   are collected, and their metas merge.
3. **If any argument failed**, `f` is not called: the result carries all
   the errors and a warning naming `f`.
4. **Otherwise call `f`** on the plain values, with a safety net: an
   exception becomes an error. If `f` returns a bucket, it is absorbed as a
   step's would be; any other value becomes the value.

`bucketize` adds no log lines of its own and doesn't capture what `f`
prints. [`wrap`](wrap.md) is the same plus tracing.

With `:fail-fast? true`, `bucketize` is exactly the plain monad's lift
(below): the result is a new bucket carrying only the *first* failed
argument's errors, with no warning, and `f`'s result is the value as it is.
It can't be combined with `:meta` or `:log-skip?`.

## The monad underneath

`bucketize` is the monad operation **lift** (liftM): make a function on
plain values work on monadic values. In [src/monad.clj](../src/monad.clj)
it is `sequence-m` on the arguments, then `fmap`. The generic version is
`monad/lift`:

```clojure
(defn add-totals [& items]
  (reduce + (map :total items)))

(def lifted-add-totals (monad/lift bucket-monad/instance add-totals))  ;; lift: add-totals, on buckets
(def bucketized-add-totals (b/bucketize add-totals))                   ;; bucketize: the same, with bucket ideas

(let [apples (shop/checkout "apple:4")  ;; a bucket: the apple line, priced
      pears (shop/checkout "pear:2")]   ;; another: the pear line, priced
  (-> (lifted-add-totals apples pears)  ;; add the two totals; a bucket with both buckets' logs
      (spouts/spill :out :stdout)))     ;; print the bucket; return its value
;; => 3.5
;; prints:
;;   ... INFO    :parsed apple:4
;;   ... INFO    :priced 4 x apple
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   === Bucket Value ===
;;   3.5

(let [apples (shop/checkout "apple:4")      ;; a bucket: the apple line, priced
      pears (shop/checkout "pear:2")]       ;; another: the pear line, priced
  (-> (bucketized-add-totals apples pears)  ;; add the two totals; a bucket with both buckets' logs
      (spouts/spill :out :stdout)))         ;; print the bucket; return its value
;; => 3.5
;; prints:
;;   ... INFO    :parsed apple:4
;;   ... INFO    :priced 4 x apple
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   === Bucket Value ===
;;   3.5
```

The same total and logs. With two failed arguments:

```clojure
(let [kiwis (shop/checkout "kiwi:2")  ;; a failed bucket: no price for kiwi
      figs (shop/checkout "fig:1")]   ;; another: no price for fig
  (-> (lifted-add-totals kiwis figs)  ;; an argument failed: add-totals is not called
      (spouts/spill :out :stdout)))   ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed kiwi:2
;;   error 1/1 (reported): no price for kiwi
;;   === Bucket Value ===
;;   nil

(let [kiwis (shop/checkout "kiwi:2")      ;; a failed bucket: no price for kiwi
      figs (shop/checkout "fig:1")]       ;; another: no price for fig
  (-> (bucketized-add-totals kiwis figs)  ;; an argument failed: add-totals is not called
      (spouts/spill :out :stdout)))       ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed kiwi:2
;;   ... INFO    :parsed fig:1
;;   ... WARNING :skipped bucketize docs.page.bucketize/add-totals: the bucket has 2 errors
;;   error 1/2 (reported): no price for kiwi
;;   error 2/2 (reported): no price for fig
;;     from bucket: ...
;;   === Bucket Value ===
;;   nil
```

Bucket ideas that are not part of lift:
- **Every argument is looked at.** The generic lift stops at the first
  failed argument and drops the rest, logs included. `bucketize` keeps all
  errors and logs, so you see that the fig failed too.
- **The result continues the first argument**: its id and name. The
  generic lift builds a new bucket.
- **Plain values are welcome** as arguments, and the skip is logged.

## Before: the legacy code

```clojure
(legacy/line-total {:sku "pear" :qty 2})
;; => 1.5
;; prints:
;;   pricing 2 x pear

(legacy/line-total {:sku "kiwi" :qty 2})
;; throws: ExceptionInfo: no price for kiwi
;; prints:
;;   pricing 2 x kiwi
```

## After: with `bucketize`

`bucketize` makes the legacy function safe to call on the result of a
bucket step, without changing it:

```clojure
(def line-total (b/bucketize legacy/line-total))  ;; line-total, taking and returning buckets

(-> (shop/parse-line "pear:2")    ;; a bucket from a step
    (line-total)                  ;; the parsed line, priced; this bucket continues
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => 1.5
;; prints:
;;   pricing 2 x pear
;;   ... INFO    :parsed pear:2
;;   === Bucket Value ===
;;   1.5
```

`pricing 2 x pear` went straight to the console: `bucketize` doesn't
capture output. The `parsed pear:2` log came along from the argument. When
the legacy code throws, or an argument already failed:

```clojure
(-> (shop/parse-line "kiwi:2")    ;; a bucket from a step
    (line-total)                  ;; line-total throws: the exception becomes the error
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   pricing 2 x kiwi
;;   ... INFO    :parsed kiwi:2
;;   error 1/1 (thrown): ExceptionInfo: no price for kiwi
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...
;;   === Bucket Value ===
;;   nil

(-> (shop/parse-line "pear:two")  ;; a bucket from a step
    (line-total)                  ;; the argument failed: line-total is not called
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped bucketize legacy.shop/line-total: the bucket has 1 error
;;   error 1/1 (reported): bad quantity in "pear:two"
;;   === Bucket Value ===
;;   nil
```

## See also

[`wrap`](wrap.md) (the same, traced) · [`stir-in`](stir-in.md) for one
bucket · [index](README.md)
