# `gather-with`

`gather-with` runs a step on each item of a batch and
[gathers](gather.md) the results into one bucket. Every failure is kept.

## What this page calls

- `legacy/register`: existing code. It checks a user and creates their
  account, printing what it does, and throws when a check fails.
- `wrap`: turns a legacy function into a step (see [`wrap`](wrap.md)).
- `signup/register`: a step written for bucket that checks a user and
  creates their account.
- `b/gather-with`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/gather-with step items & options)   ; => one bucket holding the vector of the steps' values
```

`step` takes a plain value and returns a bucket. Options come after the
items, in pairs; they are those of [`gather`](gather.md):

| Option | Default | What it does |
|---|---|---|
| `:logs-fn` | `log/combine` | How the logs combine: a function called with each result's log vector, in item order. `log/combine` keeps them all, shared history once; `log/chronological` sorts them by `:time`. |
| `:meta-fn` | `merge` | How the metas combine: a function called with the metas in order, returning the combined meta. `merge` lets later metas win; `(fn [m & _] m)` keeps the first. |
| `:errors-fn` | `concat` | How the errors combine: a function called with each result's error vector, in item order. `concat` keeps all of them; `(fn [& es] (first (filter seq es)))` only the first failing one's. |
| `:fail-fast?` | `false` | `true` behaves exactly like the plain monad's map-m: the step isn't called on the items after the first failure. Can't be combined with `:logs`, `:meta` or `:errors`. |

## How `gather-with` works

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
(let [users [ann bob cy]]                                        ;; Bob has no email, Cy is under 18
  (-> (monad/map-m bucket-monad/instance signup/register users)  ;; mapM: register each user, then sequence
      (spouts/spill)))                              ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   ... WARNING :skipped pass signup/check-age: the bucket has 1 error
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   error 1/1 (reported): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil

(-> (b/gather-with signup/register [ann bob cy])  ;; register each user; a new bucket holding the vector of values
    (spouts/spill))                  ;; print the bucket; return its value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     nil
;;     nil]
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   ... WARNING :skipped pass signup/check-age: the bucket has 1 error
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   ... INFO    :email ok for Cy
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   error 1/2 (reported): ExceptionInfo: no email for Bob
;;     from bucket: ...
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   error 2/2 (reported): ExceptionInfo: Cy is under 18
;;     from bucket: ...
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;    nil
;;    nil]
```

Bucket ideas that are not part of mapM:
- **Every item is looked at.** The generic version stops at the first
  failure (Cy is never reported); `gather-with` reports both, tagged with
  the bucket they came from, and keeps Ann's result.
- **Each call is protected**: a step that throws fails its own item, not
  the whole batch.
- **Options** choose how logs, meta and errors combine.

## Before: the legacy code

Registering a batch with the legacy code stops at the first bad user:

```clojure
(mapv legacy/register [ann bob cy])
;; throws: ExceptionInfo: no email for Bob
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
```

## After: with `gather-with`

A wrapped legacy function is a step, so the batch runs to the end and
reports every bad user, with each call traced:

```clojure
(-> (b/gather-with (wrap legacy/register) [ann bob cy])  ;; register each user, traced; one bucket for all
    (spouts/spill))                         ;; print the bucket; return its value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     nil
;;     nil]
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :<-- legacy.signup/register
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Bob", :age 40}]
;;   ... INFO    :<-- legacy.signup/register
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :    email ok for Cy
;;   ... INFO    :<-- legacy.signup/register
;;   error 1/2 (thrown): ExceptionInfo: no email for Bob
;;   from bucket: ...
;;   ex-data: {:name "Bob"}
;;   stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   error 2/2 (thrown): ExceptionInfo: Cy is under 18
;;   from bucket: ...
;;   ex-data: {:name "Cy", :age 15}
;;   stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   nil
;;   nil]
```

## In code written for bucket

With a step written for bucket, one bucket holds the whole batch: every
item's log lines in order, and the vector of results:

```clojure
(-> (b/gather-with signup/register [ann dee])  ;; register each user; a new bucket holding the vector of values
    (spouts/spill))               ;; print the bucket; return its value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   ... INFO    :email ok for Dee
;;   ... INFO    :age ok for Dee
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;    {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

An `:errors-fn` that keeps only the first failing bucket's errors reports
one failure, when the rest would be noise:

```clojure
(-> (b/gather-with signup/register [bob cy]
                   :errors-fn (fn [& es] (first (filter seq es))))  ;; both fail; keep only the first error
    (spouts/spill))                                  ;; print the bucket; return its value
;; => [nil nil]
;; prints:
;;   ... WARNING :skipped pass signup/check-age: the bucket has 1 error
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   ... INFO    :email ok for Cy
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   error 1/1 (reported): ExceptionInfo: no email for Bob
;;     from bucket: ...
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   [nil nil]
```

`:fail-fast? true` stops at the first failure instead, exactly like the
plain monad: the step isn't called on the items after it, so it has no
effects there either. The result carries that failure's errors, the logs
before it and a nil value:

```clojure
(-> (b/gather-with signup/register [ann bob dee] :fail-fast? true)  ;; stop at Bob; Dee is never registered
    (spouts/spill))                                    ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   ... WARNING :skipped pass signup/check-age: the bucket has 1 error
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   error 1/1 (reported): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

## See also

[`gather`](gather.md) · [`brigade`](brigade.md) makes a step to gather
with · [index](README.md)
