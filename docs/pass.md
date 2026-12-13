# `pass`

`pass` runs the next step of a job on the value inside a bucket. A step is
a function that takes a plain value and returns a bucket. The bucket carries
everything the steps logged and every error, from one step to the next.

## What this page calls

- `legacy/parse-line` and `legacy/line-total`: existing code. They take and
  return plain values, print as they go, and throw on bad input.
- `shop/parse-line` and `shop/price`: the same two steps written for
  bucket. They return a bucket and log what they did.
- `wrap`: turns a legacy function into a step (see [`wrap`](wrap.md)).
- `b/grab`: puts the first value in a bucket (see [`grab`](grab.md)).
- `b/pass`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value. Every example ends with it, so you see all that the bucket
  holds.

## How `pass` works

```clojure no-run
(b/pass bucket step)
(b/pass bucket step :meta :merge :on-failure :skip :log-skip? true)
```

`(b/pass bucket step)` does this:

1. **Did the bucket already fail?** If it has errors, `step` is not called.
   The bucket is returned as it is, plus a `:warning` log line that names
   the step: `skipped pass shop/price: the bucket has 1 error`.
2. **Run the step on the contents.** The step gets the bucket's value,
   never the bucket itself, and returns a small bucket of its own: its
   result, its log lines, its errors. A safety net catches a step that
   throws, or returns something that isn't a bucket: that becomes an
   error. Nothing escapes as an exception.
3. **Pour the step's bucket in.** Its value replaces the contents, its
   errors are added, its logs go after the ones already there, and its
   meta is merged in. Then the step's bucket is thrown away.

The bucket stays where it is the whole time. It keeps its `:id` and
`:name`, so a chain of steps is one bucket from start to end, and each
step does its work on what's inside. This is what sets `pass` apart from
[`stir-in`](stir-in.md): `stir-in` runs a plain function on the contents
and puts the result back in, while `pass` runs a step and pours the whole
bucket it returns, logs and errors too, into yours.

Name a bucket and the name survives the whole chain:

```clojure
(-> (b/grab "pear:2" :name "order-7")               ;; a new bucket named order-7, holding "pear:2"
    (b/pass shop/parse-line)                        ;; run parse-line on the contents ("pear:2"); pour its result and logs into order-7
    (b/pass shop/price)                             ;; run price on the contents; pour its result and logs into order-7
    (spouts/spill :out :stdout :name-out :stdout))  ;; print order-7, its name first; return its value
;; => {:sku "pear", :qty 2, :total 1.5}
;; prints:
;;   === Bucket Name ===
;;   "order-7"
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2, :total 1.5}
```

So the output of a chain is the logs of every step in order, then any
errors, then the value of the last step.

Options:
- `:meta`: how the step's meta combines with the bucket's: `:merge`
  (default, the step's keys win), `:take-first`, `:take-last`,
  `[:take-if pred]` or a function.
- `:on-failure`: `:skip` (default), `:continue` (call the step even after a
  failure, keeping the errors) or `[:continue-if pred]`.
- `:log-skip?`: log the skip warning (default `true`).

## The monad underneath

`pass` is the monad operation **bind**. The generic version is
`monad/bind`, from [src/monad.clj](../src/monad.clj): it takes a monad
instance first, then the monadic value and the step. With the bare Bucket
instance, `bucket-monad/instance`, it runs on buckets:

```clojure
(let [order (b/grab "pear:2")                                           ;; a new bucket holding "pear:2"
      parsed (monad/bind bucket-monad/instance order shop/parse-line)]  ;; bind: run parse-line on the contents; pour its result and logs into order
  (spouts/spill parsed :out :stdout))                                   ;; print the bucket; return its value
;; => {:sku "pear", :qty 2}
;; prints:
;;   ... INFO    :parsed pear:2
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2}

(-> (b/grab "pear:2")             ;; a new bucket holding "pear:2"
    (b/pass shop/parse-line)      ;; run parse-line on the contents; pour its result and logs into this bucket
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => {:sku "pear", :qty 2}
;; prints:
;;   ... INFO    :parsed pear:2
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2}
```

On a success the two give the same bucket. The differences show up once
something fails:

```clojure
(let [order (b/grab "kiwi:2")                                             ;; a new bucket holding "kiwi:2"
      parsed (monad/bind bucket-monad/instance order shop/parse-line)     ;; run parse-line on the contents; pour its result and logs in
      priced (monad/bind bucket-monad/instance parsed shop/price)         ;; run price on the contents: it fails; its error is poured in
      priced-again (monad/bind bucket-monad/instance priced shop/price)]  ;; failed: skipped, bucket unchanged
  (spouts/spill priced-again :out :stdout))                               ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed kiwi:2
;;   error 1/1 (reported): no price for kiwi
;;   === Bucket Value ===
;;   nil

(-> (b/grab "kiwi:2")             ;; a new bucket holding "kiwi:2"
    (b/pass shop/parse-line)      ;; run parse-line on the contents; pour its result and logs in
    (b/pass shop/price)           ;; run price on the contents: it fails; its error is poured in
    (b/pass shop/price)           ;; failed: skipped, with a warning
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed kiwi:2
;;   ... WARNING :skipped pass shop/price: the bucket has 1 error
;;   error 1/1 (reported): no price for kiwi
;;   === Bucket Value ===
;;   nil
```

The bind version skips the second `shop/price` silently; `pass` logs a
warning for it. Pass `:log-skip? false` and `pass` is plain bind again: the
same chain prints exactly what `monad/bind` printed, with no warning:

```clojure
(-> (b/grab "kiwi:2")                     ;; a new bucket holding "kiwi:2"
    (b/pass shop/parse-line)              ;; run parse-line on the contents; pour its result and logs in
    (b/pass shop/price)                   ;; run price on the contents: it fails; its error is poured in
    (b/pass shop/price :log-skip? false)  ;; failed: skipped, silently
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed kiwi:2
;;   error 1/1 (reported): no price for kiwi
;;   === Bucket Value ===
;;   nil
```

A failed bucket then comes out of `pass` exactly as it went in:

```clojure
(let [failed (shop/checkout "kiwi:2")]                     ;; a failed bucket
  (= failed (b/pass failed shop/price :log-skip? false)))  ;; skipped silently: the same bucket back
;; => true
```

Bucket ideas that are not part of bind itself:
- **A skipped step is logged.** The monad laws want a failed value to pass
  through untouched, so the bare instance skips silently. `pass` adds a
  warning, so the log tells you which steps never ran.
  Pass `:log-skip? false` to get plain bind back: the failed bucket comes
  out exactly as it went in. Binding `bucket.core.step/*log-skips?*` to
  `false` does the same for a whole block of code.
- **Options.** `:on-failure` can run a step on a failed bucket, and `:meta`
  says how meta combines. Plain bind has neither.
- Both versions catch exceptions and reject non-bucket returns. That is in
  the Bucket instance itself: failures never escape a bucket as exceptions.

## Before: the legacy code

The legacy code prices a line in two calls. It prints along the way and
returns a plain number:

```clojure
(legacy/line-total (legacy/parse-line "pear:2"))
;; => 1.5
;; prints:
;;   pricing 2 x pear
```

With a fruit it has no price for, it throws. The caller sees one exception
and nothing about what ran before it:

```clojure
(legacy/line-total (legacy/parse-line "kiwi:2"))
;; throws: ExceptionInfo: no price for kiwi
;; prints:
;;   pricing 2 x kiwi
```

## After: with `pass`

Wrap each legacy function to make it a step, and pass the bucket through
them. The legacy code itself doesn't change:

```clojure
(-> (b/grab "pear:2")                  ;; a new bucket holding "pear:2"
    (b/pass (wrap legacy/parse-line))  ;; run parse-line on the contents, traced; pour its result and trace in
    (b/pass (wrap legacy/line-total))  ;; run line-total on the contents, traced; pour its result and trace in
    (spouts/spill :out :stdout))       ;; print the bucket; return its value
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
```

Each call is in the logs: the `-->` line when it starts, its arguments,
what it printed, what it returned, and the `<--` line when it ends. Now
the failing line:

```clojure
(-> (b/grab "kiwi:2")                  ;; a new bucket holding "kiwi:2"
    (b/pass (wrap legacy/parse-line))  ;; run parse-line on the contents, traced; pour its result and trace in
    (b/pass (wrap legacy/line-total))  ;; run line-total on the contents: it throws; the exception is poured in as the error
    (spouts/spill :out :stdout))       ;; print the bucket; return its value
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

Nothing was thrown. The bucket holds the trace up to the failure, and the
exception is its error. The value is `nil` because the job didn't finish.

## In code written for bucket

Steps written for bucket chain directly and log in their own words. With
`:on-failure :continue`, a step runs even after a failure. Here it records
an audit line:

```clojure
(defn audit [item]
  (b/grab item :logs (log/log [] "audited")))  ;; a new bucket: the same item, one log line

(-> (b/grab "kiwi:2")                     ;; a new bucket holding "kiwi:2"
    (b/pass shop/parse-line)              ;; run parse-line on the contents; pour its result and logs in
    (b/pass shop/price)                   ;; run price on the contents: it fails; its error is poured in
    (b/pass audit :on-failure :continue)  ;; failed, but run audit on the contents anyway; pour its logs in; the error stays
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :parsed kiwi:2
;;   ... INFO    :audited
;;   error 1/1 (reported): no price for kiwi
;;   === Bucket Value ===
;;   nil
```

## See also

[`stir-in`](stir-in.md) for plain functions · [`brigade`](brigade.md) to
name a chain of steps · [`recover`](recover.md) to handle a failure ·
[index](README.md)
