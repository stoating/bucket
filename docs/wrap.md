# `wrap`

`wrap` calls an ordinary function and gives you a bucket with the whole
call recorded: when it started and ended, its arguments, what it printed,
what it returned, or the exception it threw.

## What this page calls

- `legacy/register-all` and `legacy/check-email`: existing code. They take
  and return users, print as they go, and throw when a check fails.
- `signup/register`, `signup/greeting`: a step and a plain function
  written for bucket.
- `wrap`: the function this page is about.
- `secret/mark`: marks a value as secret; `secret/*secret-keys*`: the map
  keys whose values are always redacted.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(wrap f & args)             ; call f now, returning a bucket
(wrap options f & args)     ; the same, with an options map first
(wrap f)                    ; a function of buckets or values, returning a bucket
(wrap options f)            ; the same, with options
```

The options map comes first, so arguments are never taken for options; a
zero-argument `f` is called as `((wrap f))`. `wrap` always records the
`-->` and `<--` lines of the call; how much of its arguments, printed
lines and returned value is recorded is the recording function's choice
(`:record-fn`, see [Logging](logging.md#what-is-recorded-recording-functions)),
and what is printed of the logs is the log function's, given where they
are printed (see [Logging](logging.md#what-is-printed-log-functions)). The
options:

| Option | Default | What it does |
|---|---|---|
| `:grab-if` | `(complement bucket?)` | Which arguments become buckets: a predicate called with each argument; the ones it accepts are grabbed, the rest must already be buckets. `(constantly false)` requires buckets; `(constantly true)` grabs buckets too, so `f` receives a bucket as its value. |
| `:meta-fn` | `merge` | How the arguments' metas and the returned bucket's combine: a function called with the metas in order, returning the combined meta. `merge` lets later metas win; `(fn [m & _] m)` keeps the first. |
| `:fn-name` | from `f` | The name in the `-->` / `<--` lines and skip warnings. By default `f`'s `:name` metadata, or a name rebuilt from its class. |
| `:throw-if` | none | A predicate on the exception: when it returns truthy, the exception propagates; otherwise it becomes the error, as with every bucket operation. `any?` lets every exception through. |
| `:capture-stdout?` | `true` | Record what `f` prints as log lines; `false` lets it through to the terminal. |
| `:record-fn` | `(record/standard)` | What is recorded of the arguments, printed lines and returned value: a recording function (see [Logging](logging.md#what-is-recorded-recording-functions)). Secrets are redacted after it, whatever it returns. |
| `:unwrap-secrets?` | `false` | Whether `f` gets the real text of values marked with `secret/mark`. With `false`, `f` receives them still marked (a `Secret` that prints as `<redacted>`), so nothing can leak. With `true`, `f` receives the plain values (inside maps, vectors, sets and lists too), for plain functions that use a secret, such as an HTTP client. The logs never show the secret either way: while `f` runs, its text is hidden from every log line and error message. What `f` returns is not hidden, so don't return or keep the secret in the value. |

What the `returning:` line shows of a value is the function's own choice:
a var with `:bucket/show-return` metadata, `(fn [value] shown)` such as
`count`, records that instead of the value. A view that throws records
`<could not be logged: ...>`; the call still succeeds.

## How `wrap` works

`wrap` is three functions composed, each doing one thing:

```clojure no-run
(wrap f) = (b/bucketize (b/trace (b/step f)))
```

- [`step`](step.md) makes `f` a step: its output logged, its exceptions
  errors, marked arguments unwrapped only when asked (`:unwrap-secrets? true`).
- [`trace`](trace.md) records the step's calls: `-->`, `args:`,
  `returning:` and `<--`.
- [`bucketize`](bucketize.md) lets the traced step take values or buckets.

Its options go to the piece they belong to. When the call happens:

1. **Make every argument a bucket**: plain values are grabbed, buckets are
   used as they are. If an argument bucket failed, `f` isn't called (a
   warning says so) and the errors carry over.
2. **Record `--> name`**, then the arguments. Every value is recorded as
   a copy with its secrets already `<redacted>` (marked values, flagged
   keys, and what looks like a password, key or token), so nothing later
   can print them.
3. **Call `f`, made a [`step`](step.md),** on the plain values: everything
   it prints is captured into the logs (indented under the `-->` line)
   instead of going to the console, and an exception becomes the error.
   Marked secrets reach `f` still marked, unless `:unwrap-secrets? true`
   unwraps them. The step does this; `wrap` only adds
   the `-->`, `args:`, `returning:` and `<--` lines around it.
4. **Record the returned value** and `<-- name`. If `f` threw, the
   exception becomes the bucket's error instead, and there is no
   `returning:` line. By default the line shows `(passing previous
   result)` when `f` returned the very collection a wrapped call inside it
   returned, else `f`'s view of the value when it has one.
5. If `f` returned a bucket, it is used as is (its logs are added), so
   wrapping a step only adds the trace.

The result continues the first argument's bucket (its id and name).

The entries are data (`{:kind :args :fn "..." :value [...]}`); `spill`
and `log/print` turn them into the lines below with
[`log/standard`](logging.md#what-is-printed-log-functions), which also
cuts large values down to size.

Steps 1 and 5 are `bucketize`'s, step 3 is `step`'s, and steps 2 and 4
are `trace`'s.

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
(def traced-register-all (instrument/traced bucket-monad/instance legacy/register-all))  ;; traced: register-all, returning buckets

(-> (traced-register-all [ann bob])  ;; call register-all: a new bucket, one log entry per event
    (spouts/spill))     ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :args: [[{:name "Ann", :email "ann@example.com", :age 34} {:name "Bob", :age 40}]]
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   ... INFO    :<-- legacy.signup/register-all
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;   ex-data: {:name "Bob"}
;;   stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil

(-> (wrap legacy/register-all [ann bob])  ;; the same call through wrap
    (spouts/spill))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                            {:name "Bob", :age 40}]]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/register-all
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

The same events, the same error. Bucket ideas that are not part of
`traced`:

- **Layout**: the body of a call is indented under its `-->` line, and
  wrapped calls made inside it nest further in.
- **Secrets and size**: arguments and return values are recorded with
  their secrets redacted, and printed cut down to size; marked arguments
  reach the function unwrapped.
- **Arguments may be buckets**: plain values are grabbed, the result
  continues the first argument's bucket, and if an argument already failed
  the call is skipped with a warning.
- **A function that returns a bucket** has its logs and errors kept, so
  wrapping a step only adds the trace.

## Before: the legacy code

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

(legacy/register-all [ann bob])
;; throws: ExceptionInfo: no email for Bob
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
```

## After: with `wrap`

The same calls, unchanged, wrapped:

```clojure
(-> (wrap legacy/register-all [ann dee])  ;; call register-all: a new bucket with the result and trace
    (spouts/spill))          ;; print the bucket; return its value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;   {:name "Dee", :email "dee@example.com", :age 52}]]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    email ok for Dee
;;   ... INFO    :    age ok for Dee
;;   ... INFO    :    creating account for Dee
;;   ... INFO    :    returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}]

(-> (wrap legacy/register-all [ann bob])  ;; register-all throws: a new bucket with the trace and the error
    (spouts/spill))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                            {:name "Bob", :age 40}]]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/register-all
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

Nothing reached the console while the legacy code ran: its output is in
the logs, in order, between the call's `-->` and `<--` lines.

Keep secrets out of the record. Marked values, the values of flagged
keys, and keys and text that look secret are recorded as `<redacted>`.
A marked argument reaches the function still marked, so nothing can leak;
a plain function that needs the text asks for it with `:unwrap-secrets?
true` (see [Secrets](secrets.md#marking-a-value)):

```clojure
(defn charge [card amount]
  (println "charging" amount)
  {:charged amount :last4 (subs card 15)})

(-> (wrap {:unwrap-secrets? true} charge (secret/mark "4242 4242 4242 4242") 2.0)  ;; charge gets the real card number; the log doesn't
    (spouts/spill))                           ;; print the bucket; return its value
;; => {:charged 2.0, :last4 "4242"}
;; prints:
;;   ... INFO    :--> docs.page.wrap/charge
;;   ... INFO    :    args: [<redacted> 2.0]
;;   ... INFO    :    charging 2.0
;;   ... INFO    :    returning: {:charged 2.0, :last4 "4242"}
;;   ... INFO    :<-- docs.page.wrap/charge
;;   === Bucket Value ===
;;   {:charged 2.0, :last4 "4242"}

(-> (binding [secret/*secret-keys* #{:card}]                ;; flag :card while the call is recorded
      (wrap identity {:user "Ann" :card "4242 4242 4242 4242"}))  ;; :card is redacted in the logs
    (spouts/spill))                                 ;; print the bucket; return its value
;; => {:user "Ann", :card "4242 4242 4242 4242"}
;; prints:
;;   ... INFO    :--> clojure.core/identity
;;   ... INFO    :    args: [{:user "Ann", :card <redacted>}]
;;   ... INFO    :    returning: {:user "Ann", :card <redacted>}
;;   ... INFO    :<-- clojure.core/identity
;;   === Bucket Value ===
;;   {:user "Ann", :card "4242 4242 4242 4242"}
```

`(wrap f)` makes a reusable, safe version of a legacy function, which is
also a step for [`pass`](pass.md):

```clojure
(def check-email (wrap legacy/check-email))  ;; check-email, returning a traced bucket

(-> (check-email bob)             ;; it throws: a new bucket with the trace and the error
    (spouts/spill))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :    args: [{:name "Bob", :age 40}]
;;   ... INFO    :<-- legacy.signup/check-email
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

## In code written for bucket

Wrapping a plain function makes it a step, with its call traced next to
the logs of the steps around it:

```clojure
(-> (b/grab ann)                     ;; a new bucket holding Ann
    (b/pass signup/register)         ;; run register on the contents; pour its result and logs into this bucket
    (b/pass (wrap signup/greeting))  ;; run greeting on the contents, traced; pour its result and trace in
    (spouts/spill))     ;; print the bucket; return its value
;; => "Welcome, Ann!"
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   ... INFO    :--> signup/greeting
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}]
;;   ... INFO    :    returning: "Welcome, Ann!"
;;   ... INFO    :<-- signup/greeting
;;   === Bucket Value ===
;;   "Welcome, Ann!"
```

## See also

[`wrap-ns`](wrap-ns.md) (every function of a namespace) ·
[`step`](step.md) (the same without tracing) · [`trace`](trace.md)
(tracing any step) · [`bucketize`](bucketize.md) (lift a function to take
buckets) · [`fill`](fill.md)
(trace without changing the code) · [index](README.md)
