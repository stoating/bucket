# `failed?`

`failed?` answers "did it work?" for a bucket: it is true when the bucket
has any errors, whatever its value.

## What this page calls

- `legacy/order-total`: existing code. It returns the total of order lines,
  printing each line it prices, and throws for a fruit it has no price for.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `b/failed?`: the function this page is about.
- `spouts/drain-value`, `spouts/drain-errors`: take the value or the errors
  out of a bucket (see [`drain-*`](drains.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `failed?` works

```clojure no-run
(b/failed? bucket)
```

It checks one thing: is the bucket's `:errors` vector non-empty? The value
plays no part. A failed bucket usually has the value `nil`, but a `nil`
value on its own is not a failure, and an error with no message still
counts.

## Before: the legacy code

Legacy code says "it didn't work" by throwing. To find out, the caller
needs a `try`, and the exception is all it gets:

```clojure
(defn respond [lines]
  (try
    {:status 200 :body (legacy/order-total lines)}
    (catch Exception e
      {:status 422 :body (ex-message e)})))

(respond ["apple:4" "kiwi:2"])
;; => {:status 422, :body "no price for kiwi"}
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x kiwi
```

The printed line went to the console, not into the response or any log.

## After: with `failed?`

Call the legacy code through `wrap`, then branch on `failed?`. Spill the
bucket so the whole story is kept:

```clojure
(defn respond-with-bucket [lines]
  (let [bucket (wrap legacy/order-total lines)]                        ;; call order-total: a new bucket with the result and trace
    (spouts/spill bucket :out :stdout :value-out :none)                ;; print its logs and errors
    (if (b/failed? bucket)                                             ;; any errors?
      {:status 422 :body (map :message (spouts/drain-errors bucket))}  ;; yes: the error messages
      {:status 200 :body (spouts/drain-value bucket)})))               ;; no: the value

(respond-with-bucket ["apple:4" "kiwi:2"])
;; => {:status 422, :body ("no price for kiwi")}
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:4" "kiwi:2"]]
;;   ... INFO    :    pricing 4 x apple
;;   ... INFO    :    pricing 2 x kiwi
;;   ... INFO    :<-- legacy.shop/order-total
;;   error 1/1 (thrown): ExceptionInfo: no price for kiwi
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...

(respond-with-bucket ["apple:4" "pear:2"])
;; => {:status 200, :body 3.5}
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:4" "pear:2"]]
;;   ... INFO    :    pricing 4 x apple
;;   ... INFO    :    pricing 2 x pear
;;   ... INFO    :    returning: 3.5
;;   ... INFO    :<-- legacy.shop/order-total
```

## In code written for bucket

Split a batch into what worked and what didn't:

```clojure
(let [results (map shop/checkout ["apple:4" "kiwi:2" "pear:2"])                 ;; one bucket per line
      {worked false broken true} (group-by b/failed? results)]                  ;; split by failed?
  {:totals (map (comp :total spouts/drain-value) worked)                        ;; the totals of those that worked
   :errors (mapcat (comp (partial map :message) spouts/drain-errors) broken)})  ;; the errors of the rest
;; => {:totals (2.0 1.5), :errors ("no price for kiwi")}
```

## See also

[`bucket?`](is-bucket.md) · [`recover`](recover.md) ·
[`gather`](gather.md) combines a batch into one bucket · [index](README.md)
