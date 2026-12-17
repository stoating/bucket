# Instrumenting a file: some functions as buckets, some as another monad

A legacy file doesn't have to move to bucket all at once, or all the same
way. This page takes one existing namespace and gives each function the
wrapper that fits it: the steps of a sign-up become traced bucket steps,
and a plain check becomes a function returning an Either (a value, or why
there isn't one). The file itself isn't changed, so the code already
calling it keeps working.

## What this page calls

- `legacy.signup` (aliased `legacy`): the existing file. `check-email` and
  `check-age` return the user or throw, `create-account` activates the
  user (printing as it goes), and `register` and `register-all` do all of
  it for one user or many.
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
(legacy/check-email ann)
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   email ok for Ann

(legacy/check-email bob)
;; throws: ExceptionInfo: no email for Bob

(-> ann
    legacy/check-age
    legacy/create-account)
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   age ok for Ann
;;   creating account for Ann
```

## Choosing what goes where

| Function | Becomes | Why |
|---|---|---|
| `check-age`, `create-account` | bucket steps (`wrap-ns`) | they are the steps of a sign-up: we want every call traced, its printed output kept, and a failure to stop the steps after it |
| `check-email` | Either (`instrument-ns`) | a pure check, also called on its own to validate a form: the answer is the user or a reason, and a trace would be noise |
| `register`, `register-all` | left as they are | they call the others themselves; existing callers keep using them |

## The bucket functions

`wrap-ns` wraps the whole namespace; keep the functions that should be
bucket steps:

```clojure
(def signup-steps (-> (wrap-ns 'legacy.signup)                      ;; every function of legacy.signup, as a traced step
                      (select-keys [:check-age :create-account])))  ;; keep the two sign-up steps

(-> (b/grab ann)                             ;; a new bucket holding Ann
    (b/pass (:check-age signup-steps))       ;; run check-age on the contents, traced; pour its result and trace in
    (b/pass (:create-account signup-steps))  ;; run create-account on the contents, traced; pour its result and trace in
    (spouts/spill))             ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :--> legacy.signup/check-age
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- legacy.signup/check-age
;;   ... INFO    :--> legacy.signup/create-account
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :<-- legacy.signup/create-account
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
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

(def checks (-> (instrument/instrument-ns either 'legacy.signup)  ;; every function of legacy.signup, returning an Either
                (select-keys [:check-email])))                    ;; keep the check

(mapv (:check-email checks) [ann bob])
;; => [[:right {:name "Ann", :email "ann@example.com", :age 34}]
;;     [:left "no email for Bob"]]
;; prints:
;;   email ok for Ann
```

No exception, no logs: the user or the reason there isn't one. Either's
own operations work on the result, and skip a failure:

```clojure
(monad/fmap either :email ((:check-email checks) ann))
;; => [:right "ann@example.com"]

(monad/fmap either :email ((:check-email checks) bob))
;; => [:left "no email for Bob"]
```

## Other ways to instrument a file

`instrument-ns` returns an ordinary map: its keys are the functions' names
as keywords, its values the instrumented functions, so `(:check-email
checks)` is the instrumented `check-email`. Nothing is added to the
namespace.
The monad you pass decides what the functions return, so the same file can
be instrumented in other ways.

**One function, not a namespace.** `instrument/instrument` does it for a
single function:

```clojure
(def email-check (instrument/instrument either legacy/check-email))  ;; check-email, returning an Either

(email-check dee)
;; => [:right {:name "Dee", :email "dee@example.com", :age 52}]
;; prints:
;;   email ok for Dee
```

**As buckets, bare.** The Bucket monad (`bucket-monad/instance`) goes
where `either` went. Each function returns a bucket holding its result, or
failed with its exception, with no logs:

```clojure
(def bucket-checks (-> (instrument/instrument-ns bucket-monad/instance 'legacy.signup)  ;; every function of legacy.signup, returning a bucket
                       (select-keys [:check-email])))                                   ;; keep the check

(-> ((:check-email bucket-checks) ann)  ;; call check-email: a new bucket holding the user
    (spouts/spill))        ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   email ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}

(-> ((:check-email bucket-checks) bob)  ;; call check-email: it throws; a new bucket with the error
    (spouts/spill))        ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

**As buckets, traced.** Give `instrument-ns` a third argument,
`instrument/traced`, and each call is also recorded. This needs a monad
that carries a log (`monad.writer/MonadWriter`): the Bucket monad does,
Either doesn't. The lines are plain, one per event of the call:

```clojure
(def traced-steps (-> (instrument/instrument-ns bucket-monad/instance 'legacy.signup instrument/traced)  ;; every function, returning a traced bucket
                      (select-keys [:create-account])))                                                  ;; keep create-account

(-> ((:create-account traced-steps) ann)  ;; call create-account: a new bucket, one log entry per event
    (spouts/spill))          ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :--> legacy.signup/create-account
;;   ... INFO    :args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :creating account for Ann
;;   ... INFO    :returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :<-- legacy.signup/create-account
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

**As bucket steps, with `wrap-ns`**, as in [The bucket
functions](#the-bucket-functions) above. This is the version to use in
bucket code. Compared with the bare Bucket monad, its functions also take
buckets as arguments (a failed one skips the call), indent the trace and
nest the calls made inside, redact secrets, and call through the var. The
bare version passes a bucket argument to the legacy code as it is:

```clojure
(-> ((:check-email bucket-checks) (b/grab ann))  ;; the bucket itself reaches check-email: it has no :email
    b/failed?)                                   ;; did it fail?
;; => true

(-> ((:check-email (wrap-ns 'legacy.signup)) (b/grab ann))  ;; wrap-ns uses the bucket's contents, Ann
    (spouts/spill))                            ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- legacy.signup/check-email
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
```

## Using them together

The two halves meet where a bucket step needs the check. A small function
turns an Either into a bucket: a `:right` value is grabbed, a `:left`
reason becomes the bucket's error. With it, the check becomes the first
step of a sign-up:

```clojure
(defn either->bucket [[side detail]]
  (if (= :right side)
    (b/grab detail)
    (b/grab nil :errors [detail])))

(defn check-email
  "Step: the user, if they have an email."
  [user]
  (let [email-check (:check-email checks)]
    (-> (email-check user)  ;; check the email: an Either
        either->bucket)))   ;; as a bucket: the user, or the reason as the error

(-> (b/grab bob)                             ;; a new bucket holding Bob
    (b/pass check-email)                     ;; run check-email on the contents: no email; its error is poured in
    (b/pass (:check-age signup-steps))       ;; failed: skipped, with a warning
    (b/pass (:create-account signup-steps))  ;; failed: skipped, with a warning
    (spouts/spill))             ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped pass legacy.signup/check-age: the bucket has 1 error
;;   ... WARNING :skipped pass legacy.signup/create-account: the bucket has 1 error
;;   error 1/1 (reported): no email for Bob
;;   === Bucket Value ===
;;   nil
```

`create-account` never ran, so no account was created and nothing was
printed: the bucket says why in one error, after the steps that were
skipped.

## The legacy file still works

Nothing above changed `legacy.signup`. Its functions still call each other
with plain values, and existing callers get what they always got:

```clojure
(legacy/register-all [ann dee])
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
;;   email ok for Dee
;;   age ok for Dee
;;   creating account for Dee
```

## See also

[`wrap-ns`](wrap-ns.md) · [`wrap`](wrap.md) (one function) ·
[`bucketize`](bucketize.md) · [`trace!`](trace-vars.md) and [`fill`](fill.md)
(trace calls without changing them) · [index](README.md)
