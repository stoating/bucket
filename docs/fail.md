# `fail`

`fail` marks a bucket you already have as failed: it adds errors and sets
the value to `nil`, keeping everything else.

## What this page calls

- `legacy/order-total`: existing code. It returns the total of order lines
  like `["plum:3"]`, printing each line it prices.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `b/fail`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `fail` works

```clojure no-run
(b/fail bucket error ...)
```

1. Each error is turned into an error entry: a string becomes
   `{:message "..."}`, an exception keeps the exception and its message, a
   map is kept as it is (it should have a `:message`).
2. The entries are added after the bucket's existing errors.
3. `:value` is set to `nil`: a failed bucket has no result.
4. The `:id`, `:name`, `:logs` and `:meta` stay as they were, so the record
   of what happened before the failure is kept.

[`grab`](grab.md) with `:errors` makes a new failed bucket instead.

## Before: the legacy code

The legacy code returns a total for any order. A new rule says orders over
3.00 need approval, and the old code doesn't know about it:

```clojure
(legacy/order-total ["plum:3"])
;; => 3.75
;; prints:
;;   pricing 3 x plum
```

## After: with `fail`

Call the legacy code through `wrap`, then fail the bucket when the rule is
broken:

```clojure
(defn needs-approval [bucket]
  (if (> (:value bucket) 3)
    (b/fail bucket {:message "orders over 3.00 need approval"  ;; the same bucket, failed: value nil
                   :data {:total (:value bucket)}})            ;; the error keeps the total as data
    bucket))                                                   ;; small enough: unchanged

(-> (wrap legacy/order-total ["plum:3"])  ;; call order-total: a new bucket with the result and trace
    needs-approval                        ;; over 3.00: failed
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["plum:3"]]
;;   ... INFO    :    pricing 3 x plum
;;   ... INFO    :    returning: 3.75
;;   ... INFO    :<-- legacy.shop/order-total
;;   error 1/1 (reported): orders over 3.00 need approval
;;     data: {:total 3.75}
;;   === Bucket Value ===
;;   nil
```

The trace of the legacy call is still there, followed by the new error with
its data. The value is gone, so nothing later in the chain uses a total
that wasn't approved. A small order passes through unchanged:

```clojure
(-> (wrap legacy/order-total ["apple:2"])  ;; call order-total: a new bucket with the result and trace
    needs-approval                         ;; under 3.00: unchanged
    (spouts/spill :out :stdout))           ;; print the bucket; return its value
;; => 1.0
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:2"]]
;;   ... INFO    :    pricing 2 x apple
;;   ... INFO    :    returning: 1.0
;;   ... INFO    :<-- legacy.shop/order-total
;;   === Bucket Value ===
;;   1.0
```

## In code written for bucket

Inside a step, `fail` reads well when you are already holding the bucket
you are building:

```clojure
(defn limit-order [item]
  (cond-> (b/grab item)                                              ;; a new bucket holding the item
    (> (:total item) 3) (b/fail "orders over 3.00 need approval")))  ;; over 3.00: the same bucket, failed

(-> (shop/checkout "plum:3")      ;; a bucket: the plum line, priced at 3.75
    (b/pass limit-order)          ;; run limit-order on the contents; pour its error into this bucket
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed plum:3
;;   ... INFO    :priced 3 x plum
;;   error 1/1 (reported): orders over 3.00 need approval
;;   === Bucket Value ===
;;   nil
```

## See also

[`grab`](grab.md) · [`failed?`](failed.md) · [`recover`](recover.md) ·
[index](README.md)
