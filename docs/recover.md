# `recover`

`recover` handles a failed bucket: it is the `catch` of a bucket chain.
You give it a function that looks at the errors and returns the bucket to
carry on with.

## What this page calls

- `legacy/order-total`: existing code. It returns the total of order
  lines, printing each line it prices, and throws for a fruit it has no
  price for.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `shop/parse-line`, `shop/price`: steps written for bucket.
- `b/recover`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `recover` works

```clojure no-run
(b/recover bucket handler)
(b/recover bucket handler :meta :merge)
```

1. **No errors?** The bucket is returned untouched; `handler` isn't called.
2. **Call `(handler errors)`** with the bucket's errors vector, with a
   safety net.
3. **Replace the failure** with the bucket the handler returned: its value
   and errors are taken (a successful bucket clears the errors, a failed
   one replaces them), and its logs are added. When the result is a
   success, an `:info` line records what was recovered from:
   `recovered from 1 error: ...`. The id, name and earlier logs are kept.
4. If the handler throws, or returns something that isn't a bucket, the
   original errors are kept and that problem is added to them.

`recover` is not a monad operation: it is `catchError` from MonadError,
the part that says what to do with a failure.

## Before: the legacy code

The legacy way to recover is `try`/`catch`. It works, but it hides what
happened:

```clojure
(defn total-or-zero [lines]
  (try
    (legacy/order-total lines)
    (catch Exception _
      0)))

(total-or-zero ["apple:4" "kiwi:2"])
;; => 0
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x kiwi
```

The caller gets `0` and can't tell a free order from a broken one.

## After: with `recover`

```clojure
(-> (wrap legacy/order-total ["apple:4" "kiwi:2"])  ;; call order-total: a failed bucket with the trace
    (b/recover (fn [_errors] (b/grab 0)))           ;; failed: pour the handler's bucket (0) in instead; log what it recovered from
    (spouts/spill :out :stdout))                    ;; print the bucket; return its value
;; => 0
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:4" "kiwi:2"]]
;;   ... INFO    :    pricing 4 x apple
;;   ... INFO    :    pricing 2 x kiwi
;;   ... INFO    :<-- legacy.shop/order-total
;;   ... INFO    :recovered from 1 error: ExceptionInfo: no price for kiwi
;;   === Bucket Value ===
;;   0
```

The value is the same `0`, but the bucket still tells the story: the trace
up to the exception, then the line saying what was recovered from.

The handler can look at the errors and only recover from some of them.
Returning a failed bucket keeps the failure:

```clojure
(defn price-or-zero [lines]
  (-> (wrap legacy/order-total lines)                  ;; call order-total: a new bucket with the result and trace
      (b/recover (fn [errors]                          ;; if it failed, look at the errors
                   (if (str/starts-with? (:message (first errors)) "no price")
                     (b/grab 0)                        ;; a missing price: carry on with 0
                     (b/grab nil :errors errors))))))  ;; anything else: still failed

(-> (price-or-zero ["pear:two"])  ;; a bad quantity, not a missing price
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["pear:two"]]
;;   ... INFO    :<-- legacy.shop/order-total
;;   error 1/1: ExceptionInfo: bad quantity in "pear:two"
;;     ex-data: {:line "pear:two"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: bad quantity in "pear:two"
;;   ...
;;   === Bucket Value ===
;;   nil
```

## In code written for bucket

Fall back to a second source and keep going:

```clojure
(def cached-prices {"kiwi" 0.40})

(defn price-from-cache [{:keys [sku qty] :as item}]
  (if-let [unit (cached-prices sku)]
    (-> (b/grab (assoc item :total (* unit qty)))                    ;; a new bucket holding the priced item
        (log/info (str "priced " qty " x " sku " from the cache")))  ;; with a log line
    (b/grab nil :errors [(str "no cached price for " sku)])))        ;; a new failed bucket

(defn price-with-fallback [item]
  (b/recover (shop/price item)                         ;; price it the usual way
             (fn [_errors] (price-from-cache item))))  ;; if that failed, from the cache

(-> (b/grab "kiwi:2")             ;; a new bucket holding "kiwi:2"
    (b/pass shop/parse-line)      ;; run parse-line on the contents; pour its result and logs into this bucket
    (b/pass price-with-fallback)  ;; run price-with-fallback on the contents (no price, so the cache); pour its result and logs in
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => {:sku "kiwi", :qty 2, :total 0.8}
;; prints:
;;   ... INFO    :parsed kiwi:2
;;   ... INFO    :recovered from 1 error: no price for kiwi
;;   ... INFO    :priced 2 x kiwi from the cache
;;   === Bucket Value ===
;;   {:sku "kiwi", :qty 2, :total 0.8}
```

## See also

[`fail`](fail.md) · [`failed?`](failed.md) · [index](README.md)
