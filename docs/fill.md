# `fill`

`fill` calls a function and fills a bucket with what happened inside it:
its return value (or the exception that escaped it), everything it
printed, and every call it made to a [funneled](funnel.md) function. The
code being traced doesn't change at all.

## What this page calls

- `legacy/register-all`, `legacy/register`: existing code.
  `register-all` calls `register` for each user, which calls
  `check-email`, `check-age` and `create-account`. They print as they go
  and throw when a check fails.
- `signup/greeting`: a plain function written for bucket.
- `b/funnel!`, `b/unfunnel!`: choose which functions `fill` records (see
  [`funnel!`](funnel.md)).
- `b/fill`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/fill f & args)             ; call f with args now, recording what it did
(b/fill options f & args)     ; the same, with an options map first
(b/fill (fn [] ...))          ; a block of code
(partial b/fill f)            ; a step, for pass, brigade or gather-with
```

The options map comes first, so the arguments can come last:

| Option | Default | What it does |
|---|---|---|
| `:name` | none | The name of the new bucket. |
| `:meta` | `{}` | The meta of the new bucket (a map). |
| `:log-return?` | `true` | Log the `returning:` line of each recorded call. |
| `:capture-stdout?` | `true` | Record what the code prints as log lines. |
| `:check-secrets?` | `true` | Redact logged values that look like passwords, keys or tokens. |
| `:secret-keys` | `#{}` | Map keys whose values are always logged as `<redacted>`, at any depth. |
| `:log-limits` | `{}` | Size limits for the logged arguments and return values, over the defaults: a map of some of `:max-items` 25, `:max-depth` 6, `:max-string` 200, `:max-lines` 40, `:max-chars` 4000 (`nil` turns one off), or `false` for no limits. |
| `:args-limits` | `{}` | The same, for the `args:` lines only. |
| `:return-limits` | `{}` | The same, for the `returning:` lines only. |

## How `fill` works

1. **Start a trace** for this call only, and capture what is printed.
2. **Call `(f arg ...)`.** Each time a funneled function is called inside,
   it records `--> name`, its `args:`, what it prints, `returning: ...`
   and `<-- name (caller)`, indented by how deep the call is. Exceptions
   pass through the code exactly as before, so its own `try`/`catch` still
   works; the trace records where they were thrown.
3. **Build the bucket**: the value `f` returned, or, if an exception
   escaped `f`, that exception as the error; the trace as the logs.

Pass the function and its arguments, not the result of calling it:
`(b/fill (f x))` has already run `f` before `fill` sees it.

[`wrap`](wrap.md) records one call and changes the function into one that
returns a bucket. `fill` leaves every function as it is and records the
calls between them.

## Before: the legacy code

```clojure
(legacy/register-all [ann cy])
;; throws: ExceptionInfo: Cy is under 18
;; prints:
;;   creating account for Ann
```

The exception says what went wrong, but not how the code got there.

## After: with `fill`

Funnel the legacy namespace, then fill. You get the whole call tree with
arguments and results:

```clojure
(b/funnel! 'legacy.signup)  ;; record calls to legacy.signup's functions, inside fill

(-> (b/fill legacy/register-all [ann dee])  ;; call register-all: a new bucket with every funneled call
    (spouts/spill :out :stdout))            ;; print the bucket; return its value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                            {:name "Dee", :email "dee@example.com", :age 52}]]
;;   ... INFO    :    --> legacy.signup/register
;;   ... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :        --> legacy.signup/check-email
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :        <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/check-age
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :        <-- legacy.signup/check-age (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/create-account
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            creating account for Ann
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :        <-- legacy.signup/create-account (legacy.signup/register)
;;   ... INFO    :        returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :    <-- legacy.signup/register (legacy.signup/register-all)
;;   ... INFO    :    --> legacy.signup/register
;;   ... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :        --> legacy.signup/check-email
;;   ... INFO    :            args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :            returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :        <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/check-age
;;   ... INFO    :            args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :            returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :        <-- legacy.signup/check-age (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/create-account
;;   ... INFO    :            args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :            creating account for Dee
;;   ... INFO    :            returning: {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;;   ... INFO    :        <-- legacy.signup/create-account (legacy.signup/register)
;;   ... INFO    :        returning: {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;;   ... INFO    :    <-- legacy.signup/register (legacy.signup/register-all)
;;   ... INFO    :    returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;                                {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;    {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

When it throws, the trace shows how far it got, and which calls the
exception passed through on its way out:

```clojure
(-> (b/fill legacy/register-all [ann cy])  ;; it throws: the trace up to the throw, and the error
    (spouts/spill :out :stdout))           ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                            {:name "Cy", :email "cy@example.com", :age 15}]]
;;   ... INFO    :    --> legacy.signup/register
;;   ... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :        --> legacy.signup/check-email
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :        <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/check-age
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :        <-- legacy.signup/check-age (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/create-account
;;   ... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :            creating account for Ann
;;   ... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :        <-- legacy.signup/create-account (legacy.signup/register)
;;   ... INFO    :        returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :    <-- legacy.signup/register (legacy.signup/register-all)
;;   ... INFO    :    --> legacy.signup/register
;;   ... INFO    :        args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :        --> legacy.signup/check-email
;;   ... INFO    :            args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :            returning: {:name "Cy", :email "cy@example.com", :age 15}
;;   ... INFO    :        <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :        --> legacy.signup/check-age
;;   ... INFO    :            args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... ERROR   :            threw ExceptionInfo: Cy is under 18
;;   ... INFO    :        <-- legacy.signup/check-age (legacy.signup/register, threw)
;;   ... INFO    :    <-- legacy.signup/register (legacy.signup/register-all, threw)
;;   ... INFO    :<-- legacy.signup/register-all (threw)
;;   error 1/1 (thrown): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil

(b/unfunnel!)  ;; stop recording
```

## In code written for bucket

`(partial b/fill f)` is a step, so legacy code can sit in the middle of a
new pipeline while it is replaced piece by piece:

```clojure
(b/funnel! 'legacy.signup)  ;; record calls to legacy.signup's functions, inside fill

(-> (b/grab dee)                               ;; a new bucket holding Dee
    (b/pass (partial b/fill legacy/register))  ;; run the old code on the contents, traced; pour its result and trace in
    (b/stir-in signup/greeting)                ;; run greeting (new code) on the contents; put the result back in
    (spouts/spill :out :stdout))               ;; print the bucket; return its value
;; => "Welcome, Dee!"
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :    --> legacy.signup/check-email
;;   ... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :        returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :    <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :    --> legacy.signup/check-age
;;   ... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :        returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :    <-- legacy.signup/check-age (legacy.signup/register)
;;   ... INFO    :    --> legacy.signup/create-account
;;   ... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :        creating account for Dee
;;   ... INFO    :        returning: {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;;   ... INFO    :    <-- legacy.signup/create-account (legacy.signup/register)
;;   ... INFO    :    returning: {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;;   ... INFO    :<-- legacy.signup/register
;;   === Bucket Value ===
;;   "Welcome, Dee!"

(b/unfunnel!)  ;; stop recording
```

## See also

[`funnel!`](funnel.md) · [`with-funnels`](with-funnels.md) ·
[`wrap`](wrap.md) · [index](README.md)
