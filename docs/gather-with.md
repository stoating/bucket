# `gather-with`

`gather-with` runs a step on each item of a batch and
[gathers](gather.md) the results into one bucket. Every failure is kept.

## What this page calls

- `legacy/parse-line`: existing code. It turns `"apple:4"` into
  `{:sku "apple" :qty 4}` and throws on a bad quantity.
- `wrap`: turns a legacy function into a step (see [`wrap`](wrap.md)).
- `shop/checkout`: a step written for bucket that parses and prices a line.
- `b/gather-with`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `gather-with` works

```clojure no-run
(b/gather-with step items)
(b/gather-with step items :logs :concat :meta :merge :errors :collect)
```

1. **Call the step on each item**, with the same safety net as
   [`pass`](pass.md): an exception or a non-bucket return becomes that
   item's error.
2. **Gather the buckets** as [`gather`](gather.md) does: a new bucket whose
   value is the vector of results, with every log and error, each tagged
   with the bucket it came from.

The items come last, so `gather-with` threads with `->>`. It takes the
same options as `gather`.

## The monad underneath

`gather-with` is the monad operation **mapM** (traverse): map a step over
a list, then sequence. The generic version is `monad/map-m`:

```clojure
(let [lines ["apple:4" "kiwi:2" "fig:1"]]                      ;; kiwi and fig have no price
  (-> (monad/map-m bucket-monad/instance shop/checkout lines)  ;; mapM: checkout each line, then sequence
      (spouts/spill :out :stdout)))                            ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed apple:4
;;   ... INFO    :priced 4 x apple
;;   ... INFO    :parsed kiwi:2
;;   error 1/1 (reported): no price for kiwi
;;   === Bucket Value ===
;;   nil

(-> (b/gather-with shop/checkout ["apple:4" "kiwi:2" "fig:1"])  ;; checkout each line; a new bucket holding the vector of values
    (spouts/spill :out :stdout))                                ;; print the bucket; return its value
;; => [{:sku "apple", :qty 4, :total 2.0} nil nil]
;; prints:
;;   ... INFO    :parsed apple:4
;;   ... INFO    :priced 4 x apple
;;   ... INFO    :parsed kiwi:2
;;   ... INFO    :parsed fig:1
;;   error 1/2 (reported): no price for kiwi
;;     from bucket: ...
;;   error 2/2 (reported): no price for fig
;;     from bucket: ...
;;   === Bucket Value ===
;;   [{:sku "apple", :qty 4, :total 2.0} nil nil]
```

Bucket ideas that are not part of mapM:
- **Every item is looked at.** The generic version stops at the first
  failure (the fig is never reported); `gather-with` reports both, tagged
  with the bucket they came from, and keeps the apple's result.
- **Each call is protected**: a step that throws fails its own item, not
  the whole batch.
- **Options** choose how logs, meta and errors combine.

## Before: the legacy code

Parsing a batch with the legacy code stops at the first bad line:

```clojure
(mapv legacy/parse-line ["apple:4" "pear:two" "plum:x"])
;; throws: ExceptionInfo: bad quantity in "pear:two"
```

## After: with `gather-with`

A wrapped legacy function is a step, so the batch runs to the end and
reports every bad line, with each call traced:

```clojure
(-> (b/gather-with (wrap legacy/parse-line) ["apple:4" "pear:two" "plum:x"])  ;; parse each line, traced; one bucket for all
    (spouts/spill :out :stdout))                                              ;; print the bucket; return its value
;; => [{:sku "apple", :qty 4} nil nil]
;; prints:
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["apple:4"]
;;   ... INFO    :    returning: {:sku "apple", :qty 4}
;;   ... INFO    :<-- legacy.shop/parse-line
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["pear:two"]
;;   ... INFO    :<-- legacy.shop/parse-line
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["plum:x"]
;;   ... INFO    :<-- legacy.shop/parse-line
;;   error 1/2 (thrown): ExceptionInfo: bad quantity in "pear:two"
;;     from bucket: ...
;;     ex-data: {:line "pear:two"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: bad quantity in "pear:two"
;;   ...
;;   error 2/2 (thrown): ExceptionInfo: bad quantity in "plum:x"
;;     from bucket: ...
;;     ex-data: {:line "plum:x"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: bad quantity in "plum:x"
;;   ...
;;   === Bucket Value ===
;;   [{:sku "apple", :qty 4} nil nil]
```

## In code written for bucket

With a step written for bucket, one bucket holds the whole batch: every
item's log lines in order, and the vector of results:

```clojure
(-> (b/gather-with shop/checkout ["apple:4" "pear:2"])  ;; checkout each line; a new bucket holding the vector of values
    (spouts/spill :out :stdout))                        ;; print the bucket; return its value
;; => [{:sku "apple", :qty 4, :total 2.0} {:sku "pear", :qty 2, :total 1.5}]
;; prints:
;;   ... INFO    :parsed apple:4
;;   ... INFO    :priced 4 x apple
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   === Bucket Value ===
;;   [{:sku "apple", :qty 4, :total 2.0} {:sku "pear", :qty 2, :total 1.5}]
```

`:errors :take-first` reports only the first failure, when the rest would
be noise:

```clojure
(-> (b/gather-with shop/checkout ["kiwi:2" "fig:1"] :errors :take-first)  ;; both fail; keep only the first error
    (spouts/spill :out :stdout))                                          ;; print the bucket; return its value
;; => [nil nil]
;; prints:
;;   ... INFO    :parsed kiwi:2
;;   ... INFO    :parsed fig:1
;;   error 1/1 (reported): no price for kiwi
;;     from bucket: ...
;;   === Bucket Value ===
;;   [nil nil]
```

`:fail-fast? true` stops at the first failure instead, exactly like the
plain monad: the step isn't called on the items after it, so it has no
effects there either. The result carries that failure's errors, the logs
before it and a nil value:

```clojure
(-> (b/gather-with shop/checkout ["apple:4" "kiwi:2" "pear:2"] :fail-fast? true)  ;; stop at kiwi; pear is never checked out
    (spouts/spill :out :stdout))                                                  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed apple:4
;;   ... INFO    :priced 4 x apple
;;   ... INFO    :parsed kiwi:2
;;   error 1/1 (reported): no price for kiwi
;;   === Bucket Value ===
;;   nil
```

## See also

[`gather`](gather.md) · [`brigade`](brigade.md) makes a step to gather
with · [index](README.md)
