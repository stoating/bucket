# `wrap`

`wrap` calls an ordinary function and gives you a bucket with the whole
call recorded: when it started and ended, its arguments, what it printed,
what it returned, or the exception it threw.

## What this page calls

- `legacy/order-total` and `legacy/parse-line`: existing code. They take
  and return plain values, print as they go, and throw on bad input.
- `shop/checkout`, `shop/add-shipping`: a step and a plain function
  written for bucket.
- `wrap`: the function this page is about.
- `secret/mark`: marks a value as secret.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `wrap` works

```clojure no-run
(wrap f a b ...)          ; call now
(wrap opts f a b ...)     ; call now, with options
(wrap f)                  ; a function of buckets/values returning a bucket
(wrap opts f)
```

When the call happens:

1. **Make every argument a bucket**: plain values are grabbed, buckets are
   used as they are. If an argument bucket failed, `f` isn't called (a
   warning says so) and the errors carry over.
2. **Log `--> name`**, then `args: [...]`, with secrets shown as
   `<redacted>`.
3. **Call `f`** on the plain values, with everything it prints captured
   into the logs (indented under the `-->` line) instead of going to the
   console. Marked secrets reach `f` unwrapped.
4. **Log `returning: ...`** and `<-- name`. If `f` threw, the exception
   becomes the bucket's error instead, and there is no `returning:` line.
5. If `f` returned a bucket, it is used as is (its logs are added), so
   wrapping a step only adds the trace.

The result continues the first argument's bucket (its id and name).

Common options: `:log-args?`, `:log-return?`, `:log-function?`,
`:redirect-stdout?` (all default `true`), `:secret-keys`, `:log-limits`,
`:fn-name`, `:grab-args`. See the docstring for the full list.

[`bucketize`](bucketize.md) is `wrap` without steps 2 to 4: it is the
monad operation lift, and `wrap` adds the tracing on top.

## The monad underneath

Calling a plain function and recording the call isn't specific to
buckets. [src/monad/instrument.clj](../src/monad/instrument.clj) has it
for any monad that can fail and carry a log (one implementing
`monad.error/MonadError` and `monad.writer/MonadWriter`, as the Bucket
monad does): `instrument/traced` runs the function, turns an
exception into a failure, and `tell`s one log entry for each event of the
call: `-->`, `args:`, each printed line, `returning:` and `<--`.
`wrap` is `instrument/traced` on the Bucket monad:

```clojure
(def traced-order-total (instrument/traced bucket-monad/instance legacy/order-total))  ;; traced: order-total, returning buckets

(-> (traced-order-total ["apple:4" "kiwi:2"])  ;; call order-total: a new bucket, one log entry per event
    (spouts/spill :out :stdout))               ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :args: [["apple:4" "kiwi:2"]]
;;   ... INFO    :pricing 4 x apple
;;   ... INFO    :pricing 2 x kiwi
;;   ... INFO    :<-- legacy.shop/order-total
;;   error 1/1 (thrown): ExceptionInfo: no price for kiwi
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...
;;   === Bucket Value ===
;;   nil

(-> (wrap legacy/order-total ["apple:4" "kiwi:2"])  ;; the same call through wrap
    (spouts/spill :out :stdout))                    ;; print the bucket; return its value
;; => nil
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
;;   === Bucket Value ===
;;   nil
```

The same events, the same error. Bucket ideas that are not part of
`traced`:

- **Layout**: the body of a call is indented under its `-->` line, and
  wrapped calls made inside it nest further in.
- **Secrets and size**: arguments and return values are rendered with
  marked values and `:secret-keys` redacted and within `:log-limits`;
  marked arguments reach the function unwrapped.
- **Arguments may be buckets**: plain values are grabbed, the result
  continues the first argument's bucket, and if an argument already failed
  the call is skipped with a warning.
- **A function that returns a bucket** has its logs and errors kept, so
  wrapping a step only adds the trace.

## Before: the legacy code

```clojure
(legacy/order-total ["apple:4" "pear:2"])
;; => 3.5
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x pear

(legacy/order-total ["apple:4" "kiwi:2"])
;; throws: ExceptionInfo: no price for kiwi
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x kiwi
```

## After: with `wrap`

The same calls, unchanged, wrapped:

```clojure
(-> (wrap legacy/order-total ["apple:4" "pear:2"])  ;; call order-total: a new bucket with the result and trace
    (spouts/spill :out :stdout))                    ;; print the bucket; return its value
;; => 3.5
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:4" "pear:2"]]
;;   ... INFO    :    pricing 4 x apple
;;   ... INFO    :    pricing 2 x pear
;;   ... INFO    :    returning: 3.5
;;   ... INFO    :<-- legacy.shop/order-total
;;   === Bucket Value ===
;;   3.5

(-> (wrap legacy/order-total ["apple:4" "kiwi:2"])  ;; order-total throws: a new bucket with the trace and the error
    (spouts/spill :out :stdout))                    ;; print the bucket; return its value
;; => nil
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
;;   === Bucket Value ===
;;   nil
```

Nothing reached the console while the legacy code ran: its output is in
the logs, in order, between the call's `-->` and `<--` lines.

Keep secrets out of the record. Marked values, and the values of keys
named in `:secret-keys`, are logged as `<redacted>`:

```clojure
(defn charge [card amount]
  (println "charging" amount)
  {:charged amount :last4 (subs card 15)})

(-> (wrap charge (secret/mark "4242 4242 4242 4242") 2.0)  ;; charge gets the real card number; the log doesn't
    (spouts/spill :out :stdout))                           ;; print the bucket; return its value
;; => {:charged 2.0, :last4 "4242"}
;; prints:
;;   ... INFO    :--> docs.page.wrap/charge
;;   ... INFO    :    args: [<redacted> 2.0]
;;   ... INFO    :    charging 2.0
;;   ... INFO    :    returning: {:charged 2.0, :last4 "4242"}
;;   ... INFO    :<-- docs.page.wrap/charge
;;   === Bucket Value ===
;;   {:charged 2.0, :last4 "4242"}

(-> (wrap {:secret-keys #{:card}} identity {:user "ann" :card "4242 4242 4242 4242"})  ;; :card is redacted in the logs
    (spouts/spill :out :stdout))                                                       ;; print the bucket; return its value
;; => {:user "ann", :card "4242 4242 4242 4242"}
;; prints:
;;   ... INFO    :--> clojure.core/identity
;;   ... INFO    :    args: [{:user "ann", :card <redacted>}]
;;   ... INFO    :    returning: {:user "ann", :card <redacted>}
;;   ... INFO    :<-- clojure.core/identity
;;   === Bucket Value ===
;;   {:user "ann", :card "4242 4242 4242 4242"}
```

`(wrap f)` makes a reusable, safe version of a legacy function, which is
also a step for [`pass`](pass.md):

```clojure
(def parse-line (wrap legacy/parse-line))  ;; parse-line, returning a traced bucket

(-> (parse-line "pear:two")       ;; it throws: a new bucket with the trace and the error
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["pear:two"]
;;   ... INFO    :<-- legacy.shop/parse-line
;;   error 1/1 (thrown): ExceptionInfo: bad quantity in "pear:two"
;;     ex-data: {:line "pear:two"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: bad quantity in "pear:two"
;;   ...
;;   === Bucket Value ===
;;   nil
```

## In code written for bucket

Wrapping a plain function makes it a step, with its call traced next to
the logs of the steps around it:

```clojure
(-> (b/grab "pear:2")                  ;; a new bucket holding "pear:2"
    (b/pass shop/checkout)             ;; run checkout on the contents; pour its result and logs into this bucket
    (b/pass (wrap shop/add-shipping))  ;; run add-shipping on the contents, traced; pour its result and trace in
    (spouts/spill :out :stdout))       ;; print the bucket; return its value
;; => {:sku "pear", :qty 2, :total 6.49}
;; prints:
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   ... INFO    :--> shop/add-shipping
;;   ... INFO    :    args: [{:sku "pear", :qty 2, :total 1.5}]
;;   ... INFO    :    returning: {:sku "pear", :qty 2, :total 6.49}
;;   ... INFO    :<-- shop/add-shipping
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2, :total 6.49}
```

## See also

[`wrap-ns`](wrap-ns.md) (every function of a namespace) ·
[`bucketize`](bucketize.md) (the same without tracing) · [`fill`](fill.md)
(trace without changing the code) · [index](README.md)
