# `stir-in`

`stir-in` applies a plain function to the value inside a bucket. The
function knows nothing about buckets: it takes a value and returns a value.

## What this page calls

- `legacy/check-email`, `legacy/check-age` and `legacy/create-account`:
  existing code. They take and return a user, print as they go, and throw
  when a check fails.
- `signup/register`: a step written for bucket that checks a user and
  creates their account.
- `signup/greeting`: a plain function that returns the welcome message for
  a user.
- `b/grab`: puts the first value in a bucket (see [`grab`](grab.md)).
- `b/stir-in`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/stir-in bucket f)   ; => the bucket, its value replaced by (f value)
```

`f` is a plain function of the value. No options.

## How `stir-in` works

1. **Did the bucket already fail?** Then `f` is not called. The bucket is
   returned with a `:warning` log line naming `f`:
   `skipped stir-in legacy.signup/check-age: the bucket has 1 error`.
2. **Run `f` on the contents**, with a safety net: if it throws, the
   exception becomes the bucket's error and the value becomes `nil`.
3. **Put the result back in** as the new value. Logs, meta, id and name
   stay: it is the same bucket, with new contents.

Compare [`pass`](pass.md): a step returns a bucket of its own, and `pass`
pours that whole bucket (value, logs, errors) into yours. `stir-in`'s
function returns a plain value, so only the contents change.

`stir-in` adds no log lines of its own, and doesn't capture what `f`
prints: that still goes to the console. Use [`step`](step.md) to record
its output in the logs, or [`wrap`](wrap.md) to trace the call too.

## The monad underneath

`stir-in` is the functor operation **fmap**: apply a plain function inside
the monad. In [src/monad.clj](../src/monad.clj) it is derived from bind and
pure: `(bind m mv (fn [x] (pure m (f x))))`. The generic version is
`monad/fmap`, which takes the instance first and the bucket last:

```clojure
(let [user (b/grab "Ann")                                              ;; a new bucket holding "Ann"
      shouted (monad/fmap bucket-monad/instance str/upper-case user)]  ;; fmap: run upper-case on the contents; put the result back in
  (spouts/spill shouted))                                 ;; print the bucket; return its value
;; => "ANN"
;; prints:
;;   === Bucket Value ===
;;   "ANN"

(-> (b/grab "Ann")                ;; a new bucket holding "Ann"
    (b/stir-in str/upper-case)    ;; run upper-case on the contents; put the result back in
    (spouts/spill))  ;; print the bucket; return its value
;; => "ANN"
;; prints:
;;   === Bucket Value ===
;;   "ANN"
```

The same on a success. On a failed bucket:

```clojure
(let [no-user (b/grab nil :errors ["no user"])                            ;; a new failed bucket
      shouted (monad/fmap bucket-monad/instance str/upper-case no-user)]  ;; failed: skipped, bucket unchanged
  (spouts/spill shouted))                                    ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (reported): no user
;;   === Bucket Value ===
;;   nil

(-> (b/grab nil :errors ["no user"])  ;; a new failed bucket
    (b/stir-in str/upper-case)        ;; failed: skipped, with a warning
    (spouts/spill))      ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped stir-in clojure.string/upper-case: the bucket has 1 error
;;   error 1/1 (reported): no user
;;   === Bucket Value ===
;;   nil
```

Bucket ideas that are not part of fmap:
- **A skipped function is logged**, by name, so the logs show what never
  ran. The generic fmap skips silently, as the functor laws require.
- **The bucket comes first**, so `stir-in` threads with `->` next to
  [`pass`](pass.md). `monad/fmap` takes the function before the value, as
  in Haskell.
- Both turn an exception into an error: that comes from the Bucket
  instance's bind, which fmap is built on.

## Before: the legacy code

```clojure
(-> ann
    legacy/check-email
    legacy/check-age
    legacy/create-account)
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann

(-> bob
    legacy/check-email
    legacy/check-age
    legacy/create-account)
;; throws: ExceptionInfo: no email for Bob
```

## After: with `stir-in`

`stir-in` is the lightest way to run legacy functions on a bucket's value:
no tracing, just the safety net:

```clojure
(-> (b/grab ann)                       ;; a new bucket holding Ann
    (b/stir-in legacy/check-email)     ;; run check-email on the contents; put the result back in
    (b/stir-in legacy/check-age)       ;; run check-age on the contents; put the result back in
    (b/stir-in legacy/create-account)  ;; run create-account on the contents (it prints to the console); put the result back in
    (spouts/spill))       ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

`creating account for Ann` was printed by the legacy code as it ran. It is
not in the bucket's logs, which are empty. When the legacy code throws:

```clojure
(-> (b/grab bob)                       ;; a new bucket holding Bob
    (b/stir-in legacy/check-email)     ;; run check-email on the contents: it throws; the exception becomes the error
    (b/stir-in legacy/check-age)       ;; failed: skipped, with a warning
    (b/stir-in legacy/create-account)  ;; failed: skipped, with a warning
    (spouts/spill))       ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped stir-in legacy.signup/check-age: the bucket has 1 error
;;   ... WARNING :skipped stir-in legacy.signup/create-account: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

The exception became the error, and the functions after it were skipped,
each with a warning.

## In code written for bucket

Not every function needs to return a bucket. Keep small transformations
plain and stir them in between steps:

```clojure
(-> (b/grab ann)                  ;; a new bucket holding Ann
    (b/pass signup/register)      ;; run register (a step) on the contents; pour its result and logs in
    (b/stir-in signup/greeting)   ;; run greeting (a plain function) on the contents; put the result back in
    (spouts/spill))  ;; print the bucket; return its value
;; => "Welcome, Ann!"
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   === Bucket Value ===
;;   "Welcome, Ann!"
```

## See also

[`pass`](pass.md) for steps that return buckets ·
[`bucketize`](bucketize.md) for functions of several buckets ·
[index](README.md)
