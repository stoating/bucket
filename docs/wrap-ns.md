# `wrap-ns`

`wrap-ns` wraps every function of a namespace at once. It gives you a map
from each function's name to the function [wrapped](wrap.md): a step that
takes plain values or buckets and returns a traced bucket. The namespace
itself is left alone, so the code already using it keeps working.

## What this page calls

- `legacy/check-email`, `legacy/check-age`, `legacy/create-account`,
  `legacy/register` and `legacy/register-all`: existing code. They take and
  return users, print as they go, and throw when a check fails.
  `register` calls the first three, and `register-all` calls `register`.
- `wrap-ns`: the function this page is about.
- `b/grab`, `b/pass`: put a value in a bucket, and run a step on its
  contents (see [`pass`](pass.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(wrap-ns ns-sym)            ; => {:f (wrap #'my.ns/f), :g (wrap #'my.ns/g), ...}
(wrap-ns options ns-sym)    ; the same, with options for every function
```

The namespace must be loaded; it doesn't change. The options are those of
[`wrap`](wrap.md), used for every function.

## How `wrap-ns` works

1. **Find the functions**: the public vars of the namespace that hold a
   plain function. Macros, multimethods and values are left out. The
   namespace must already be loaded.
2. **Wrap each one** with [`wrap`](wrap.md), named after its var
   (`legacy.signup/check-email`). The step calls through the var, so a
   function that is redefined, or [traced](trace-vars.md), later is the one
   that runs.
3. **Return a map** from each function's name, as a keyword
   (`:check-email`), to its step, sorted by name.

Nothing in the namespace changes. Its functions keep calling each other
with plain values: `register` still gets a user back from `check-email`,
not a bucket. Only code that takes a step from the map gets buckets.

## The monad underneath

Doing this for a whole namespace isn't specific to buckets either:
`instrument/instrument-ns`, from
[src/monad/instrument.clj](../src/monad/instrument.clj), takes any monad
instance and a way to make one function monadic. Given `instrument/traced`
and the Bucket monad, it makes the same steps:

```clojure
(def traced-signup (instrument/instrument-ns bucket-monad/instance 'legacy.signup instrument/traced))  ;; traced: each function of legacy.signup

(keys traced-signup)
;; => (:check-age :check-email :create-account :register :register-all)

(-> ((:check-email traced-signup) ann)  ;; call check-email: a new bucket, one log entry per event
    (spouts/spill))        ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :email ok for Ann
;;   ... INFO    :returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- legacy.signup/check-email
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
```

Bucket ideas that are not part of `instrument-ns`: the steps are
[`wrap`](wrap.md)'s, so their logs are laid out and indented, secrets are
redacted, they take buckets as well as plain values, and they call through
the var.

## Before: the legacy code

```clojure
(-> ann
    legacy/check-email
    legacy/check-age)
;; => {:name "Ann", :email "ann@example.com", :age 34}

(-> bob
    legacy/check-email
    legacy/check-age)
;; throws: ExceptionInfo: no email for Bob
```

## After: with `wrap-ns`

Wrap the namespace once, then use its steps in a bucket chain:

```clojure
(def legacy-steps (wrap-ns 'legacy.signup))  ;; every function of legacy.signup, as a step

(keys legacy-steps)
;; => (:check-age :check-email :create-account :register :register-all)

(-> (b/grab ann)                          ;; a new bucket holding Ann
    (b/pass (:check-email legacy-steps))  ;; run check-email on the contents, traced; pour its result and trace in
    (b/pass (:check-age legacy-steps))    ;; run check-age on the contents, traced; pour its result and trace in
    (spouts/spill))          ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- legacy.signup/check-email
;;   ... INFO    :--> legacy.signup/check-age
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- legacy.signup/check-age
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}

(-> (b/grab bob)                          ;; a new bucket holding Bob
    (b/pass (:check-email legacy-steps))  ;; run check-email on the contents: it throws; the exception is poured in as the error
    (b/pass (:check-age legacy-steps))    ;; failed: skipped, with a warning
    (spouts/spill))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :    args: [{:name "Bob", :age 40}]
;;   ... INFO    :<-- legacy.signup/check-email
;;   ... WARNING :skipped pass legacy.signup/check-age: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

The legacy code calling itself is unchanged:

```clojure
(legacy/register ann)
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
```

Options apply to every step. Every step records its whole call; for a
shorter trace, print less of it with a
[log function](logging.md#what-is-printed-log-functions), here leaving
out the arguments and return values:

```clojure
(-> (b/grab ann)                             ;; a new bucket holding Ann
    (b/pass (:check-email legacy-steps))     ;; run check-email on the contents, traced; pour its result and trace in
    (b/pass (:create-account legacy-steps))  ;; run create-account on the contents, traced; pour its result and trace in
    (spouts/spill :log-fn (log/pipeline (log/without :args :return) (log/standard))))  ;; print it without values; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :<-- legacy.signup/check-email
;;   ... INFO    :--> legacy.signup/create-account
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/create-account
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

## See also

[`wrap`](wrap.md) (one function) · [`trace!`](trace-vars.md) and
[`fill`](fill.md) (trace the calls between functions without changing
them) · [index](README.md)
