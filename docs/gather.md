# `gather`

`gather` combines several buckets into one, whose value is the vector of
their values. Every input is looked at, so one failure doesn't hide the
others.

## What this page calls

- `legacy/order-total`: existing code. It returns the total of order
  lines, printing each line it prices, and throws at the first bad line.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `shop/checkout`: a step written for bucket that parses and prices a line.
- `b/gather`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `gather` works

```clojure no-run
(b/gather buckets)
(b/gather buckets :logs :concat :meta :merge :errors :collect)
```

1. **Check the inputs**: each must be a bucket, or `gather` throws.
2. **Make a new bucket** with a fresh id and no name. Its value is the
   vector of the inputs' values, in order (`nil` for a failed input).
3. **Collect the logs and errors** of every input. Each entry is tagged
   with `:bucket`, the id of the input it came from, so you can trace it
   back; when errors are printed, that shows as `from bucket: <id>`.
4. **Merge the metas.**

The result fails if any input failed. The options say how the parts
combine:

| Option | Choices |
|---|---|
| `:logs` | `:concat` (default), `:chronological`, `:take-first`, `:take-last`, `:drop`, `[:keep-if pred]`, a function |
| `:meta` | `:merge` (default), `:take-first`, `:take-last`, `[:take-if pred]`, a function |
| `:errors` | `:collect` (default), `:take-first`, a function |
| `:fail-fast?` | `false` (default), or `true`: stop at the first failed bucket, exactly like the plain monad's sequence (below); the result carries its errors, the logs before it and a nil value. Can't be combined with the three above |

## The monad underneath

`gather` is the monad operation **sequence**: turn a list of monadic
values into one monadic value holding a list. In
[src/monad.clj](../src/monad.clj) it binds the inputs one after the other.
The generic version is `monad/sequence-m`:

```clojure
(let [lines (map shop/checkout ["apple:4" "pear:2"])]  ;; one bucket per line, priced
  (-> (monad/sequence-m bucket-monad/instance lines)   ;; sequence: a new bucket holding the vector of values
      (spouts/spill :out :stdout)))                    ;; print the bucket; return its value
;; => [{:sku "apple", :qty 4, :total 2.0} {:sku "pear", :qty 2, :total 1.5}]
;; prints:
;;   ... INFO    :parsed apple:4
;;   ... INFO    :priced 4 x apple
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   === Bucket Value ===
;;   [{:sku "apple", :qty 4, :total 2.0} {:sku "pear", :qty 2, :total 1.5}]

(-> (map shop/checkout ["apple:4" "pear:2"])  ;; one bucket per line, priced
    b/gather                                  ;; a new bucket holding the vector of values
    (spouts/spill :out :stdout))              ;; print the bucket; return its value
;; => [{:sku "apple", :qty 4, :total 2.0} {:sku "pear", :qty 2, :total 1.5}]
;; prints:
;;   ... INFO    :parsed apple:4
;;   ... INFO    :priced 4 x apple
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   === Bucket Value ===
;;   [{:sku "apple", :qty 4, :total 2.0} {:sku "pear", :qty 2, :total 1.5}]
```

The same vector and logs. With two failed inputs:

```clojure
(let [lines (map shop/checkout ["apple:4" "kiwi:2" "fig:1"])]  ;; one bucket per line; kiwi and fig fail
  (-> (monad/sequence-m bucket-monad/instance lines)           ;; sequence: a new bucket holding the vector of values
      (spouts/spill :out :stdout)))                            ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed apple:4
;;   ... INFO    :priced 4 x apple
;;   ... INFO    :parsed kiwi:2
;;   error 1/1 (reported): no price for kiwi
;;   === Bucket Value ===
;;   nil

(-> (map shop/checkout ["apple:4" "kiwi:2" "fig:1"])  ;; one bucket per line; kiwi and fig fail
    b/gather                                          ;; a new bucket holding the vector of values
    (spouts/spill :out :stdout))                      ;; print the bucket; return its value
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

Bucket ideas that are not part of sequence:
- **Every input is looked at.** Sequence is built on bind, so it stops at
  the first failure: the fig's log and error are lost. `gather` collects
  them all.
- **The value keeps what worked**: the vector of values, with `nil` where
  an input failed. The generic version has no value at all.
- **Entries are tagged** with the bucket they came from.
- **Options** choose how logs, meta and errors combine.

## Before: the legacy code

The legacy code works through an order and stops at the first problem.
The second bad line is never seen:

```clojure
(legacy/order-total ["apple:4" "kiwi:2" "pear:two"])
;; throws: ExceptionInfo: bad quantity in "pear:two"
```

`pear:two` fails when parsing, before anything is priced, so the kiwi
problem isn't reported either.

## After: with `gather`

Run each line as its own legacy call, wrapped, and gather the buckets:

```clojure
(let [orders (map (fn [line] (wrap legacy/order-total [line]))  ;; one order-total call per line: one bucket each
                  ["apple:4" "kiwi:2" "pear:two"])]
  (-> (b/gather orders)                                         ;; a new bucket holding the totals, with every log and error
      (spouts/spill :out :stdout)))                             ;; print the bucket; return its value
;; => [2.0 nil nil]
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:4"]]
;;   ... INFO    :    pricing 4 x apple
;;   ... INFO    :    returning: 2.0
;;   ... INFO    :<-- legacy.shop/order-total
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["kiwi:2"]]
;;   ... INFO    :    pricing 2 x kiwi
;;   ... INFO    :<-- legacy.shop/order-total
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["pear:two"]]
;;   ... INFO    :<-- legacy.shop/order-total
;;   error 1/2 (thrown): ExceptionInfo: no price for kiwi
;;     from bucket: ...
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...
;;   error 2/2 (thrown): ExceptionInfo: bad quantity in "pear:two"
;;     from bucket: ...
;;     ex-data: {:line "pear:two"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: bad quantity in "pear:two"
;;   ...
;;   === Bucket Value ===
;;   [2.0 nil nil]
```

Both problems are reported, each with the id of the bucket it came from,
and the logs hold all three calls. The value keeps the apple total that
worked.

## See also

[`gather-with`](gather-with.md) (map, then gather) ·
[`collect-errors`](collect-errors.md) · [`pour-in`](pour-in.md) ·
[index](README.md)
