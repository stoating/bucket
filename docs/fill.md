# `fill`

`fill` calls a function and fills a bucket with what happened inside it:
its return value (or the exception that escaped it), everything it
printed, and every call it made to a [traced](trace-vars.md) function. The
code being traced doesn't change at all.

It is [`step`](step.md), plus a trace of whatever is traced. With nothing
traced, `(b/fill f x)` is `((b/step f) x)`: printed lines become logs, a
throw becomes the error, a returned bucket is poured in. Trace a
namespace or a function, and each call to it is traced as
[`wrap`](wrap.md) traces a call, however deep inside the code it is made.
What you trace is how you choose what `fill` traces.

## What this page calls

- `legacy/register-all`, `legacy/register`: existing code.
  `register-all` calls `register` for each user, which calls
  `check-email`, `check-age` and `create-account`. They print as they go
  and throw when a check fails.
- `signup/greeting`: a plain function written for bucket.
- `signup/check-email`, `signup/check-age`, `signup/create-account`:
  steps written for bucket; each takes a user and returns a bucket.
- `b/trace!`, `b/untrace!`: choose which functions `fill` records (see
  [`trace!`](trace-vars.md)).
- `b/fill`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.
- `log/print`: prints log entries the way `spill` does (here, one at a
  time, as `fill` streams them).

## Signature and options

```clojure no-run
(b/fill f & args)             ; call f with args now, recording what it did
(b/fill options f & args)     ; the same, with an options map first
(b/fill (fn [] ...))          ; a block of code
(partial b/fill f)            ; a step, for pass, brigade or gather-with
```

The options map comes first, so the arguments can come last. What is
printed of the recorded calls isn't an option of `fill`: it is the log
function's choice, where the logs are printed (see
[Logging](logging.md#what-is-printed-log-functions)). What is recorded of
them is the recording function's (`:record-fn`, see
[Logging](logging.md#what-is-recorded-recording-functions)).

| Option | Default | What it does |
|---|---|---|
| `:name` | none | The name of the new bucket. |
| `:meta` | `{}` | The meta of the new bucket (a map). |
| `:capture-stdout?` | `true` | Record what the code prints as log lines; `false` lets it through to the terminal. |
| `:throw-if` | none | A predicate on the exception escaping the code: when it returns truthy, the exception propagates; otherwise it becomes the error, as with every bucket operation. `any?` lets every exception through. |
| `:record-fn` | `(record/standard)` | What is recorded of each call's arguments, printed lines and returned value: a recording function. Secrets are redacted after it, whatever it returns. |
| `:stream-fn` | none | A function called with each log entry as soon as it is final, while the code runs: to print or send the trace as it happens rather than when `fill` returns. Every entry of the new bucket's logs is handed to it once, recorded and redacted as it is in the bucket, in the bucket's order. It runs with `*out*` as it was outside `fill`, so it can print; what it throws is ignored. |

## How `fill` works

1. **Start a trace** for this call only, and capture what is printed.
2. **Call `(f arg ...)`.** Each time a traced function is called inside,
   it records `--> name`, its `args:`, what it prints, `returning: ...`
   and `<-- name (caller)`, indented by how deep the call is. The values
   are recorded as copies with their secrets already redacted. Exceptions
   pass through the code exactly as before, so its own `try`/`catch` still
   works; the trace records where they were thrown. A traced function
   that returns a bucket (code written for bucket) is recorded as
   [`wrap`](wrap.md) records it: its own log lines inside the call,
   `returning:` its value, or a `<--` line naming its errors. The call's
   lines go into the bucket it returns, so they stay in order when that
   bucket is poured into the next.
3. **Build the bucket**: the value `f` returned, or, if an exception
   escaped `f`, that exception as the error; the trace as the logs. When
   `f` returns a bucket, it is poured in: its value, logs and errors.

By default, a `returning:` line shows `(passing previous result)` when the call
returns the very collection the call just above returned to it (below,
`register` hands up `create-account`'s map), with a view or without; else
the function's own view of its value when it has one
(`:bucket/show-return` metadata on the function's var, such as `count`);
else the value.

Pass the function and its arguments, not the result of calling it:
`(b/fill (f x))` has already run `f` before `fill` sees it.

[`wrap`](wrap.md) records one call and changes the function into one that
returns a bucket. `fill` leaves every function as it is and records the
calls between them.

| What is traced | What `fill` records | The same as |
|---|---|---|
| nothing | what `f` printed, its value or error | `((b/step f) x)` |
| the functions `f` calls | that, plus a trace of each call to them, nested | `step`, with `wrap`'s trace on every traced call |
| `f` itself too | that, with `f`'s own call traced at the top | `((wrap f) x)` at the top, with the calls inside it traced |

Trace for one call with [`with-tracing`](with-tracing.md), so other calls
of the same functions stay untraced.

## Before: the legacy code

```clojure
(legacy/register-all [ann cy])
;; throws: ExceptionInfo: Cy is under 18
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
;;   email ok for Cy
```

The exception says what went wrong, but not how the code got there.

## After: with `fill`

Trace the legacy namespace, then fill. You get the whole call tree with
arguments and results:

```clojure
(b/trace! 'legacy.signup)  ;; record calls to legacy.signup's functions, inside fill

(-> (b/fill legacy/register-all [ann dee])  ;; call register-all: a new bucket with every traced call
    (spouts/spill))            ;; print the bucket; return its value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;   {:name "Dee", :email "dee@example.com", :age 52}]]
;;   ... INFO    :    --> legacy.signup/register
;;   ... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :        --> legacy.signup/check-email
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            email ok for Ann
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :        <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/check-age
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            age ok for Ann
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :        <-- legacy.signup/check-age (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/create-account
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            creating account for Ann
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :        <-- legacy.signup/create-account (legacy.signup/register)
;;   ... INFO    :        returning: (passing previous result)
;;   ... INFO    :    <-- legacy.signup/register (legacy.signup/register-all)
;;   ... INFO    :    --> legacy.signup/register
;;   ... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :        --> legacy.signup/check-email
;;   ... INFO    :            args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :            email ok for Dee
;;   ... INFO    :            returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :        <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/check-age
;;   ... INFO    :            args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :            age ok for Dee
;;   ... INFO    :            returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :        <-- legacy.signup/check-age (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/create-account
;;   ... INFO    :            args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :            creating account for Dee
;;   ... INFO    :            returning: {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;;   ... INFO    :        <-- legacy.signup/create-account (legacy.signup/register)
;;   ... INFO    :        returning: (passing previous result)
;;   ... INFO    :    <-- legacy.signup/register (legacy.signup/register-all)
;;   ... INFO    :    returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

When it throws, the trace shows how far it got, and which calls the
exception passed through on its way out:

```clojure
(-> (b/fill legacy/register-all [ann cy])  ;; it throws: the trace up to the throw, and the error
    (spouts/spill))           ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;   {:name "Cy", :email "cy@example.com", :age 15}]]
;;   ... INFO    :    --> legacy.signup/register
;;   ... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :        --> legacy.signup/check-email
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            email ok for Ann
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :        <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/check-age
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            age ok for Ann
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :        <-- legacy.signup/check-age (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/create-account
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            creating account for Ann
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :        <-- legacy.signup/create-account (legacy.signup/register)
;;   ... INFO    :        returning: (passing previous result)
;;   ... INFO    :    <-- legacy.signup/register (legacy.signup/register-all)
;;   ... INFO    :    --> legacy.signup/register
;;   ... INFO    :        args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :        --> legacy.signup/check-email
;;   ... INFO    :            args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :            email ok for Cy
;;   ... INFO    :            returning: {:name "Cy", :email "cy@example.com", :age 15}
;;   ... INFO    :        <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/check-age
;;   ... INFO    :            args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... ERROR   :            threw ExceptionInfo: Cy is under 18
;;   ... INFO    :        <-- legacy.signup/check-age (legacy.signup/register, threw)
;;   ... INFO    :    <-- legacy.signup/register (legacy.signup/register-all, threw)
;;   ... INFO    :<-- legacy.signup/register-all (threw)
;;   error 1/1 (thrown): ExceptionInfo: Cy is under 18
;;   ex-data: {:name "Cy", :age 15}
;;   stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil

```

With `:stream-fn`, each entry is handed on as soon as it is final, while
the code still runs: a long call shows its trace as it goes rather than
all at once at the end. An entry is final when it is recorded (`-->`,
`args:`, a printed line), or, for what a traced function logs into the
bucket it returns, when it returns it. The bucket is the same as without
the option:

```clojure
(def streamed                                                 ;; the bucket, as without :stream-fn
  (b/fill {:stream-fn (fn [entry] (log/print [entry] :out :stdout))}  ;; print each entry as soon as it is final
          legacy/register ann))
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    --> legacy.signup/check-email
;;   ... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :        email ok for Ann
;;   ... INFO    :        returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :    <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :    --> legacy.signup/check-age
;;   ... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :        age ok for Ann
;;   ... INFO    :        returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :    <-- legacy.signup/check-age (legacy.signup/register)
;;   ... INFO    :    --> legacy.signup/create-account
;;   ... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :        creating account for Ann
;;   ... INFO    :        returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :    <-- legacy.signup/create-account (legacy.signup/register)
;;   ... INFO    :    returning: (passing previous result)
;;   ... INFO    :<-- legacy.signup/register

(b/untrace!)  ;; stop recording
```

## In code written for bucket

`(partial b/fill f)` is a step, so legacy code can sit in the middle of a
new pipeline while it is replaced piece by piece:

```clojure
(b/trace! 'legacy.signup)  ;; record calls to legacy.signup's functions, inside fill

(-> (b/grab dee)                               ;; a new bucket holding Dee
    (b/pass (partial b/fill legacy/register))  ;; run the old code on the contents, traced; pour its result and trace in
    (b/stir-in signup/greeting)                ;; run greeting (new code) on the contents; put the result back in
    (spouts/spill))               ;; print the bucket; return its value
;; => "Welcome, Dee!"
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :    --> legacy.signup/check-email
;;   ... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :        email ok for Dee
;;   ... INFO    :        returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :    <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :    --> legacy.signup/check-age
;;   ... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :        age ok for Dee
;;   ... INFO    :        returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :    <-- legacy.signup/check-age (legacy.signup/register)
;;   ... INFO    :    --> legacy.signup/create-account
;;   ... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :        creating account for Dee
;;   ... INFO    :        returning: {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;;   ... INFO    :    <-- legacy.signup/create-account (legacy.signup/register)
;;   ... INFO    :    returning: (passing previous result)
;;   ... INFO    :<-- legacy.signup/register
;;   === Bucket Value ===
;;   "Welcome, Dee!"

(b/untrace!)  ;; stop recording
```

Steps written for bucket are traced the same way. Traced, they show the
same lines as the wrapped legacy code, with their own log lines inside
each call:

```clojure
(b/trace! 'signup)  ;; record calls to signup's functions, inside fill

(-> (b/fill (fn []                                   ;; run the chain, traced
              (-> (b/grab cy)                        ;; a new bucket holding Cy
                  (b/pass signup/check-email)        ;; run check-email on the contents; pour its result and logs in
                  (b/pass signup/check-age)          ;; run check-age on the contents: it fails; its error is poured in
                  (b/pass signup/create-account))))  ;; failed: skipped, with a warning
    (spouts/spill))                                  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> signup/check-email
;;   ... INFO    :    args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :    email ok for Cy
;;   ... INFO    :    returning: {:name "Cy", :email "cy@example.com", :age 15}
;;   ... INFO    :<-- signup/check-email
;;   ... INFO    :--> signup/check-age
;;   ... INFO    :    args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :<-- signup/check-age
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   error 1/1 (reported): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil

(b/untrace!)  ;; stop recording
```

Wrapping each step, `(b/pass (wrap signup/check-email))`, prints the same.

## See also

[`trace!`](trace-vars.md) · [`with-tracing`](with-tracing.md) ·
[`wrap`](wrap.md) · [index](README.md)
