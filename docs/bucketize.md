# `bucketize`

`bucketize` turns a plain function of any number of arguments into one
that takes buckets and returns a bucket. The function itself doesn't
change.

## What this page calls

- `legacy/check-age` and `legacy/create-account`: existing code. They take
  and return a user; `check-age` throws for a user under 18, and
  `create-account` prints what it does.
- `signup/register`, `signup/check-email`: steps written for bucket,
  logging what they did.
- `b/bucketize`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/bucketize f & options)   ; => a function of buckets or values, returning a bucket
```

Options come after `f`, in pairs:

| Option | Default | What it does |
|---|---|---|
| `:meta-fn` | `merge` | How the arguments' metas combine: a function called with the metas in order, returning the combined meta. `merge` lets later metas win; `(fn [m & _] m)` keeps the first. |
| `:grab-if` | `(complement bucket?)` | Which arguments become buckets: a predicate called with each argument; the ones it accepts are grabbed, the rest must already be buckets. `(constantly false)` requires buckets; `(constantly true)` grabs buckets too, so `f` receives a bucket as its value. |
| `:throw-if` | none | A predicate on the exception `f` throws: when it returns truthy, the exception propagates; otherwise it becomes the error, as with every bucket operation. `any?` lets every exception through, as the plain monad's lift does. |
| `:fn-name` | from `f` | The name shown in skip warnings, a non-blank string. By default `f`'s `:name` metadata, or a name rebuilt from its class. |
| `:fail-fast?` | `false` | `true` behaves exactly like the plain monad's lift: a new bucket with only the first failed argument's errors, no skip warning, and `f`'s result as the value as it is. Can't be combined with `:meta`. |

## How `bucketize` works

`(b/bucketize f)` returns a new function. Calling it with arguments does
this:

1. **Make every argument a bucket.** Plain values are grabbed
   (the default `:grab-if`, `(complement b/bucket?)`). `:grab-if` is a
   predicate on each argument: the ones it accepts are grabbed, the rest must
   already be buckets. `(constantly false)` insists on buckets; `(constantly
   true)` grabs buckets too, so `f` receives them as values.
2. **Combine the argument buckets** into one: the result continues the
   *first* argument (same id and name), every argument's logs and errors
   are collected, and their metas merge.
3. **If any argument failed**, `f` is not called: the result carries all
   the errors and a warning naming `f`.
4. **Otherwise call `f`** on the plain values, with a safety net: an
   exception becomes an error. If `f` returns a bucket, it is absorbed as a
   step's would be; any other value becomes the value.

`bucketize` adds no log lines of its own, doesn't capture what `f`
prints, and passes marked secrets to `f` still marked. To have those
handled, lift a [`step`](step.md): `(b/bucketize (b/step f))` logs what
`f` prints and passes it marked values unwrapped.
[`wrap`](wrap.md) is `(b/bucketize (b/trace (b/step f)))`.

With `:fail-fast? true`, `bucketize` is exactly the plain monad's lift
(below): the result is a new bucket carrying only the *first* failed
argument's errors, with no warning, and `f`'s result is the value as it is.
It can't be combined with `:meta`.

## The monad underneath

`bucketize` is the monad operation **lift** (liftM): make a function on
plain values work on monadic values. In [src/monad.clj](../src/monad.clj)
it is `sequence-m` on the arguments, then `fmap`. The generic version is
`monad/lift`:

```clojure
(defn names [& users]
  (mapv :name users))

(def lifted-names (monad/lift bucket-monad/instance names))  ;; lift: names, on buckets
(def bucketized-names (b/bucketize names))                   ;; bucketize: the same, with bucket ideas

(let [first-user (signup/register ann)       ;; a bucket: Ann, registered
      second-user (signup/register dee)]     ;; another: Dee, registered
  (-> (lifted-names first-user second-user)  ;; the two names; a bucket with both buckets' logs
      (spouts/spill)))          ;; print the bucket; return its value
;; => ["Ann" "Dee"]
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   ... INFO    :email ok for Dee
;;   ... INFO    :age ok for Dee
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   ["Ann" "Dee"]

(let [first-user (signup/register ann)           ;; a bucket: Ann, registered
      second-user (signup/register dee)]         ;; another: Dee, registered
  (-> (bucketized-names first-user second-user)  ;; the two names; a bucket with both buckets' logs
      (spouts/spill)))              ;; print the bucket; return its value
;; => ["Ann" "Dee"]
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   ... INFO    :email ok for Dee
;;   ... INFO    :age ok for Dee
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   ["Ann" "Dee"]
```

The same names and logs. With two failed arguments:

```clojure
(let [first-user (signup/check-email bob)    ;; a failed bucket: no email for Bob
      second-user (signup/check-age cy)]     ;; another: Cy is under 18
  (-> (lifted-names first-user second-user)  ;; an argument failed: names is not called
      (spouts/spill)))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (reported): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil

(let [first-user (signup/check-email bob)        ;; a failed bucket: no email for Bob
      second-user (signup/check-age cy)]         ;; another: Cy is under 18
  (-> (bucketized-names first-user second-user)  ;; an argument failed: names is not called
      (spouts/spill)))              ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped bucketize docs.page.bucketize/names: the bucket has 2 errors
;;   error 1/2 (reported): ExceptionInfo: no email for Bob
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
;;   nil
```

Bucket ideas that are not part of lift:
- **Every argument is looked at.** The generic lift stops at the first
  failed argument and drops the rest, logs included. `bucketize` keeps all
  errors and logs, so you see that Cy failed too.
- **The result continues the first argument**: its id and name. The
  generic lift builds a new bucket.
- **Plain values are welcome** as arguments, and the skip is logged.

## Before: the legacy code

```clojure
(legacy/create-account (legacy/check-age ann))
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   age ok for Ann
;;   creating account for Ann

(legacy/create-account (legacy/check-age cy))
;; throws: ExceptionInfo: Cy is under 18
```

## After: with `bucketize`

`bucketize` makes the legacy functions safe to call on the result of a
bucket step, without changing them:

```clojure
(def check-age (b/bucketize legacy/check-age))            ;; check-age, taking and returning buckets
(def create-account (b/bucketize legacy/create-account))  ;; create-account, the same

(-> (signup/check-email ann)      ;; a bucket from a step
    (check-age)                   ;; Ann, checked; this bucket continues
    (create-account)              ;; Ann's account, created; this bucket continues
    (spouts/spill))  ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   age ok for Ann
;;   creating account for Ann
;;   ... INFO    :email ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

`creating account for Ann` went straight to the console: `bucketize`
doesn't capture output. The `email ok for Ann` log came along from the
argument. When the legacy code throws, or an argument already failed:

```clojure
(-> (signup/check-email cy)       ;; a bucket from a step
    (check-age)                   ;; check-age throws: the exception becomes the error
    (create-account)              ;; the argument failed: create-account is not called
    (spouts/spill))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :email ok for Cy
;;   ... WARNING :skipped bucketize legacy.signup/create-account: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil

(-> (signup/check-email bob)      ;; a failed bucket from a step
    (check-age)                   ;; the argument failed: check-age is not called
    (spouts/spill))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped bucketize legacy.signup/check-age: the bucket has 1 error
;;   error 1/1 (reported): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

## See also

[`step`](step.md) (printed lines as logs) · [`trace`](trace.md) ·
[`wrap`](wrap.md) (a step, traced, lifted) · [`stir-in`](stir-in.md) for one bucket · [index](README.md)
