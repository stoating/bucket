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
- `error/reported?`: true for an error entry your code reported (its
  `:kind` is `:reported`), as opposed to a thrown exception or a misuse of
  bucket.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `recover` works

```clojure no-run
(b/recover bucket handler)
(b/recover bucket handler :meta :merge)
(b/recover bucket handler :when error/reported?)
```

1. **No errors?** The bucket is returned untouched; `handler` isn't called.
2. **Check `:when`.** With `:when pred`, the handler is only called when
   `pred` accepts every error entry. If any error doesn't match, the bucket
   is returned as it is, still failed. Without `:when`, every error is
   recovered from.
3. **Call `(handler errors)`** with the bucket's errors vector, with a
   safety net.
4. **Replace the failure** with the bucket the handler returned: its value
   and errors are taken (a successful bucket clears the errors, a failed
   one replaces them), and its logs are added. When the result is a
   success, an `:info` line records what was recovered from:
   `recovered from 1 error: ...`. The id, name and earlier logs are kept.
5. If the handler or the `:when` predicate throws, or the handler returns
   something that isn't a bucket, the original errors are kept and that
   problem is added to them.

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

Recovering from everything hides failures you didn't expect. `:when`
picks the errors to recover from; any other error leaves the bucket failed:

```clojure
(defn missing-price? [error]
  (str/starts-with? (:message error) "no price"))

(defn price-or-zero [lines]
  (-> (wrap legacy/order-total lines)       ;; call order-total: a new bucket with the result and trace
      (b/recover (fn [_errors] (b/grab 0))  ;; failed with a missing price: pour 0 in instead
                 :when missing-price?)))    ;; any other error: the bucket stays failed

(-> (price-or-zero ["pear:two"])  ;; a bad quantity, not a missing price
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["pear:two"]]
;;   ... INFO    :<-- legacy.shop/order-total
;;   error 1/1 (thrown): ExceptionInfo: bad quantity in "pear:two"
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
  (b/recover (shop/price item)                        ;; price it the usual way
             (fn [_errors] (price-from-cache item))   ;; if that failed, from the cache
             :when error/reported?))                  ;; but only when price reported the failure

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

`shop/price` reports a missing price as an error, so its entry's `:kind` is
`:reported` and the cache is tried. Had `price` thrown instead (a bug, a
database down), the error would be `:thrown`, and `:when error/reported?`
would leave it a failure instead of quietly pricing from the cache:

```clojure
(defn broken-price [_item]
  (throw (ex-info "price database down" {})))

(-> (b/grab {:sku "kiwi" :qty 2})                     ;; a new bucket holding the item
    (b/pass broken-price)                             ;; the step throws: this bucket fails with a :thrown error
    (b/recover (fn [_errors] (b/grab :from-cache))    ;; not a reported failure, so the handler isn't called
               :when error/reported?)                 ;; the same bucket, still failed
    (spouts/spill :out :stdout))                      ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (thrown): ExceptionInfo: price database down
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: price database down
;;   ...
;;   === Bucket Value ===
;;   nil
```

## See also

[`fail`](fail.md) · [`failed?`](failed.md) · [index](README.md)
