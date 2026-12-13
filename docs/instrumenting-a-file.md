# Instrumenting a file: some functions as buckets, some as another monad

A legacy file doesn't have to move to bucket all at once, or all the same
way. This page takes one existing namespace and gives each function the
wrapper that fits it: the steps of an order become traced bucket steps,
and a plain lookup becomes a function returning an Either (a value, or why
there isn't one). The file itself isn't changed, so the code already
calling it keeps working.

## What this page calls

- `legacy.shop` (aliased `legacy`): the existing file. `parse-line` turns
  `"pear:2"` into `{:sku "pear" :qty 2}`, `unit-price` looks a price up,
  `line-total` prices a parsed line (printing as it goes), and
  `order-total` does all of it for an order. They throw on bad input.
- `wrap-ns`: every function of a namespace, as traced bucket steps (see
  [`wrap-ns`](wrap-ns.md)).
- `instrument/instrument-ns`: every function of a namespace, made to
  return values of any monad (from
  [src/monad/instrument.clj](../src/monad/instrument.clj)).
- `instrument/instrument`, `instrument/traced`: one function made to return
  monadic values, without or with a record of each call.
- `bucket-monad/instance`: the Bucket monad (from `bucket.core.monad`).
- `monad/fmap`: apply a plain function to the value inside a monadic value.
- `b/grab`, `b/pass`, `b/failed?`: make a bucket, run a step on its
  contents (see [`pass`](pass.md)), check whether it failed.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Before: the legacy file

```clojure
(legacy/unit-price "pear")
;; => 0.75

(legacy/unit-price "kiwi")
;; throws: ExceptionInfo: no price for kiwi

(-> "pear:2"
    legacy/parse-line
    legacy/line-total)
;; => 1.5
;; prints:
;;   pricing 2 x pear
```

## Choosing what goes where

| Function | Becomes | Why |
|---|---|---|
| `parse-line`, `line-total` | bucket steps (`wrap-ns`) | they are the steps of an order: we want every call traced, its printed output kept, and a failure to stop the steps after it |
| `unit-price` | Either (`instrument-ns`) | a pure lookup, called on its own to check prices: the answer is a price or a reason, and a trace would be noise |
| `order-total` | left as it is | it calls the others itself; existing callers keep using it |

## The bucket functions

`wrap-ns` wraps the whole namespace; keep the functions that should be
bucket steps:

```clojure
(def order-steps (-> (wrap-ns 'legacy.shop)                     ;; every function of legacy.shop, as a traced step
                     (select-keys [:parse-line :line-total])))  ;; keep the two order steps

(-> (b/grab "pear:2")                   ;; a new bucket holding "pear:2"
    (b/pass (:parse-line order-steps))  ;; run parse-line on the contents, traced; pour its result and trace in
    (b/pass (:line-total order-steps))  ;; run line-total on the contents, traced; pour its result and trace in
    (spouts/spill :out :stdout))        ;; print the bucket; return its value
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

## The Either functions

Either is a small monad: `[:right value]` for a result, `[:left reason]`
for a failure. Defined here in a few lines, it implements `monad/Monad`
and `monad.error/MonadError`, so `instrument-ns` can turn an exception
into `[:left reason]`:

```clojure
(def either
  (reify
    monad/Monad
    (pure [_ value] [:right value])
    (bind [_ result f] (if (= :right (first result)) (f (second result)) result))
    monad.error/MonadError
    (throw-error [_ failure] [:left (if (instance? Throwable failure) (ex-message failure) failure)])
    (catch-error [_ result handler] (if (= :left (first result)) (handler (second result)) result))))

(def lookups (-> (instrument/instrument-ns either 'legacy.shop)  ;; every function of legacy.shop, returning an Either
                 (select-keys [:unit-price])))                   ;; keep the lookup

(map (:unit-price lookups) ["apple" "kiwi"])
;; => ([:right 0.5] [:left "no price for kiwi"])
```

No exception, no logs: a price or the reason there isn't one. Either's
own operations work on the result, and skip a failure:

```clojure
(monad/fmap either (fn [unit] (* 2 unit)) ((:unit-price lookups) "pear"))
;; => [:right 1.5]

(monad/fmap either (fn [unit] (* 2 unit)) ((:unit-price lookups) "kiwi"))
;; => [:left "no price for kiwi"]
```

## Other ways to instrument a file

`instrument-ns` returns an ordinary map: its keys are the functions' names
as keywords, its values the instrumented functions, so `(:unit-price
lookups)` is the instrumented `unit-price`. Nothing is added to the
namespace.
The monad you pass decides what the functions return, so the same file can
be instrumented in other ways.

**One function, not a namespace.** `instrument/instrument` does it for a
single function:

```clojure
(def price-of (instrument/instrument either legacy/unit-price))  ;; unit-price, returning an Either

(price-of "plum")
;; => [:right 1.25]
```

**As buckets, bare.** The Bucket monad (`bucket-monad/instance`) goes
where `either` went. Each function returns a bucket holding its result, or
failed with its exception, with no logs:

```clojure
(def bucket-lookups (-> (instrument/instrument-ns bucket-monad/instance 'legacy.shop)  ;; every function of legacy.shop, returning a bucket
                        (select-keys [:unit-price])))                                  ;; keep the lookup

(-> ((:unit-price bucket-lookups) "pear")  ;; call unit-price: a new bucket holding the price
    (spouts/spill :out :stdout))           ;; print the bucket; return its value
;; => 0.75
;; prints:
;;   === Bucket Value ===
;;   0.75

(-> ((:unit-price bucket-lookups) "kiwi")  ;; call unit-price: it throws; a new bucket with the error
    (spouts/spill :out :stdout))           ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (thrown): ExceptionInfo: no price for kiwi
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...
;;   === Bucket Value ===
;;   nil
```

**As buckets, traced.** Give `instrument-ns` a third argument,
`instrument/traced`, and each call is also recorded. This needs a monad
that carries a log (`monad.writer/MonadWriter`): the Bucket monad does,
Either doesn't. The lines are plain, one per event of the call:

```clojure
(def traced-lookups (-> (instrument/instrument-ns bucket-monad/instance 'legacy.shop instrument/traced)  ;; every function, returning a traced bucket
                        (select-keys [:line-total])))                                                    ;; keep line-total

(-> ((:line-total traced-lookups) {:sku "pear" :qty 2})  ;; call line-total: a new bucket, one log entry per event
    (spouts/spill :out :stdout))                         ;; print the bucket; return its value
;; => 1.5
;; prints:
;;   ... INFO    :--> legacy.shop/line-total
;;   ... INFO    :args: [{:sku "pear", :qty 2}]
;;   ... INFO    :pricing 2 x pear
;;   ... INFO    :returning: 1.5
;;   ... INFO    :<-- legacy.shop/line-total
;;   === Bucket Value ===
;;   1.5
```

**As bucket steps, with `wrap-ns`**, as in [The bucket
functions](#the-bucket-functions) above. This is the version to use in
bucket code. Compared with the bare Bucket monad, its functions also take
buckets as arguments (a failed one skips the call), indent the trace and
nest the calls made inside, redact secrets, and call through the var. The
bare version passes a bucket argument to the legacy code as it is:

```clojure
(-> ((:unit-price bucket-lookups) (b/grab "pear"))  ;; the bucket itself reaches unit-price: no price for it
    b/failed?)                                      ;; did it fail?
;; => true

(-> ((:unit-price (wrap-ns 'legacy.shop)) (b/grab "pear"))  ;; wrap-ns uses the bucket's contents, "pear"
    (spouts/spill :out :stdout))                            ;; print the bucket; return its value
;; => 0.75
;; prints:
;;   ... INFO    :--> legacy.shop/unit-price
;;   ... INFO    :    args: ["pear"]
;;   ... INFO    :    returning: 0.75
;;   ... INFO    :<-- legacy.shop/unit-price
;;   === Bucket Value ===
;;   0.75
```

## Using them together

The two halves meet where a bucket step needs the lookup. A small
function turns an Either into a bucket: a `:right` value is grabbed, a
`:left` reason becomes the bucket's error. With it, the lookup becomes a
step that checks the price before anything is priced:

```clojure
(defn either->bucket [[side detail]]
  (if (= :right side)
    (b/grab detail)
    (b/grab nil :errors [detail])))

(defn check-price
  "Step: the parsed line, if its sku has a price."
  [line]
  (let [unit-price (:unit-price lookups)]
    (->> (unit-price (:sku line))           ;; look the price up: an Either
         (monad/fmap either (fn [_] line))  ;; Either's fmap: on a price, hold the line instead
         either->bucket)))                  ;; as a bucket: the line, or the reason as the error

(-> (b/grab "kiwi:2")                   ;; a new bucket holding "kiwi:2"
    (b/pass (:parse-line order-steps))  ;; run parse-line on the contents, traced; pour its result and trace in
    (b/pass check-price)                ;; run check-price on the contents: no price; its error is poured in
    (b/pass (:line-total order-steps))  ;; failed: skipped, with a warning
    (spouts/spill :out :stdout))        ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["kiwi:2"]
;;   ... INFO    :    returning: {:sku "kiwi", :qty 2}
;;   ... INFO    :<-- legacy.shop/parse-line
;;   ... WARNING :skipped pass legacy.shop/line-total: the bucket has 1 error
;;   error 1/1 (reported): no price for kiwi
;;   === Bucket Value ===
;;   nil
```

`line-total` never ran, so nothing was priced or printed: the bucket says
why in one error, after the trace of what did run.

## The legacy file still works

Nothing above changed `legacy.shop`. Its functions still call each other
with plain values, and existing callers get what they always got:

```clojure
(legacy/order-total ["apple:4" "pear:2"])
;; => 3.5
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x pear
```

## See also

[`wrap-ns`](wrap-ns.md) · [`wrap`](wrap.md) (one function) ·
[`bucketize`](bucketize.md) · [`funnel!`](funnel.md) and [`fill`](fill.md)
(trace calls without changing them) · [index](README.md)
