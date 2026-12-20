# `gather`

`gather` combines several buckets into one, whose value is the vector of
their values. Every input is looked at, so one failure doesn't hide the
others.

## What this page calls

- `legacy/register-all` and `legacy/register`: existing code. They sign
  up a batch of users or one user, printing each account they create, and
  throw at the first user without an email or under 18.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `signup/register`: a step written for bucket that checks a user and
  creates their account.
- `b/gather`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/gather buckets & options)   ; => one bucket holding the vector of their values
```

Options come after the buckets, in pairs:

| Option | Default | What it does |
|---|---|---|
| `:logs-fn` | `log/combine` | How the logs combine: a function called with each bucket's log vector, in order. `log/combine` keeps them all in bucket order, shared history once; `log/chronological` sorts them by `:time`; `(constantly [])` drops them. |
| `:meta-fn` | `merge` | How the metas combine: a function called with the metas in order, returning the combined meta. `merge` lets later metas win; `(fn [m & _] m)` keeps the first. |
| `:errors-fn` | `concat` | How the errors combine: a function called with each bucket's error vector, in order. `concat` keeps all of them; `(fn [& es] (first (filter seq es)))` only the first failing bucket's. |
| `:fail-fast?` | `false` | `true` behaves exactly like the plain monad's sequence: stop at the first failed bucket, whose errors the result carries, with the logs before it and a nil value. Can't be combined with `:logs`, `:meta` or `:errors`. |

## How `gather` works

1. **Check the inputs**: each must be a bucket, or `gather` throws.
2. **Make a new bucket** with a fresh id and no name. Its value is the
   vector of the inputs' values, in order (`nil` for a failed input).
3. **Collect the logs and errors** of every input. Each entry is tagged
   with `:bucket`, the id of the input it came from, so you can trace it
   back; when errors are printed, that shows as `from bucket: <id>`.
4. **Merge the metas.**

The result fails if any input failed. The options say how the parts
combine:

| Option | Choices |
|---|---|
| `:logs-fn` | `log/combine` (default), `log/chronological`, or any function of the log vectors, in order |
| `:meta-fn` | `merge` (default), or any function of the metas, in order |
| `:errors-fn` | `concat` (default), or any function of the error vectors, in order |
| `:fail-fast?` | `false` (default), or `true`: stop at the first failed bucket, exactly like the plain monad's sequence (below); the result carries its errors, the logs before it and a nil value. Can't be combined with the three above |

## The monad underneath

`gather` is the monad operation **sequence**: turn a list of monadic
values into one monadic value holding a list. In
[src/monad.clj](../src/monad.clj) it binds the inputs one after the other.
The generic version is `monad/sequence-m`:

```clojure
(let [registered (map signup/register [ann dee])]          ;; one bucket per user, registered
  (-> (monad/sequence-m bucket-monad/instance registered)  ;; sequence: a new bucket holding the vector of values
      (spouts/spill)))                        ;; print the bucket; return its value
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

(-> (map signup/register [ann dee])  ;; one bucket per user, registered
    b/gather                         ;; a new bucket holding the vector of values
    (spouts/spill))     ;; print the bucket; return its value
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

The same vector and logs. With two failed inputs:

```clojure
(let [registered (map signup/register [ann bob cy])]       ;; one bucket per user; Bob and Cy fail
  (-> (monad/sequence-m bucket-monad/instance registered)  ;; sequence: a new bucket holding the vector of values
      (spouts/spill)))                        ;; print the bucket; return its value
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

(-> (map signup/register [ann bob cy])  ;; one bucket per user; Bob and Cy fail
    b/gather                            ;; a new bucket holding the vector of values
    (spouts/spill))        ;; print the bucket; return its value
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

Bucket ideas that are not part of sequence:
- **Every input is looked at.** Sequence is built on bind, so it stops at
  the first failure: Cy's logs and error are lost. `gather` collects
  them all.
- **The value keeps what worked**: the vector of values, with `nil` where
  an input failed. The generic version has no value at all.
- **Entries are tagged** with the bucket they came from.
- **Options** choose how logs, meta and errors combine.

## Before: the legacy code

The legacy code works through the users and stops at the first problem.
The second bad user is never seen:

```clojure
(legacy/register-all [ann bob cy])
;; throws: ExceptionInfo: no email for Bob
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
```

Bob stops the batch, so Cy's problem isn't reported, and nothing says
that Ann's account was already created.

## After: with `gather`

Register each user as their own legacy call, wrapped, and gather the
buckets:

```clojure
(let [registered (map (fn [user] (wrap legacy/register user))  ;; one register call per user: one bucket each
                      [ann bob cy])]
  (-> (b/gather registered)          ;; a new bucket holding the users, with every log and error
      (spouts/spill)))  ;; print the bucket; return its value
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

Both problems are reported, each with the id of the bucket it came from,
and the logs hold all three calls. The value keeps Ann, whose sign-up
worked.

## See also

[`gather-with`](gather-with.md) (map, then gather) ·
[`collect-errors`](collect-errors.md) · [`pour-in`](pour-in.md) ·
[index](README.md)
