# `trace`

`trace` records a step's calls. It takes a step, a function returning a
bucket, and returns the same step with a `-->` line, the arguments, the
returned value and a `<--` line around the step's own logs. Nothing else
changes.

It works on any step: one written for bucket, or a plain function made a
step with [`step`](step.md). Traced, the two read the same.

To trace functions where they are, inside code you don't change, use
[`trace!`](trace-vars.md) and [`fill`](fill.md).

## What this page calls

- `signup/check-email`, `signup/check-age`, `signup/create-account`:
  steps written for bucket. They log what passed and return a failed
  bucket when a check fails.
- `legacy/check-email`, `legacy/check-age`, `legacy/create-account`: the
  same checks in existing code. They print what passed and throw when a
  check fails.
- `b/grab`: puts the first value in a bucket (see [`grab`](grab.md)).
- `b/pass`: runs a step on the value (see [`pass`](pass.md)).
- `b/step`: makes a plain function a step (see [`step`](step.md)).
- `b/trace`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/trace step & options)   ; => a step: (fn [& args] bucket)
```

Options come after the step, in pairs:

| Option | Default | What it does |
|---|---|---|
| `:record-fn` | `(record/standard)` | What is recorded of the arguments and the returned value: a recording function (see [Logging](logging.md#what-is-recorded-recording-functions)). Secrets are redacted after it, whatever it returns. |
| `:fn-name` | from the step | The name in the `-->` and `<--` lines. By default the step's `:name` metadata (a step made with `b/step` carries its function's name), or a name rebuilt from its class. |
| `:throw-if` | none | A predicate on the exception (from the step, or from recording its value, say realizing a lazy result): when it returns truthy, the exception propagates; otherwise it becomes the error, as with every bucket operation. `any?` lets every exception through. |

## How `trace` works

Calling the traced step with arguments:

1. **Record `--> name`**, then the arguments. Every value is recorded as a
   copy with its secrets already `<redacted>`, so nothing later can print
   them.
2. **Call the step**, one level deeper: the logs it makes, and the traced
   calls inside it, nest under the `-->` line. The text of marked
   arguments is hidden from everything recorded meanwhile; the arguments
   themselves reach the step as they are (unwrapping them is `step`'s
   choice).
3. **Record the returned value** and `<-- name`. If the step failed, there
   is no `returning:` line (the `<--` entry's data names the errors, for
   exporters).

The result is the step's bucket with those lines added. A step that
returns a plain value instead has it grabbed.

Inside [`fill`](fill.md), a traced step is recorded as a traced var's call
is: the `-->` line goes into what `fill` collects as the call starts, so
`fill`'s `:stream-fn` has it then, before the calls the step makes. A
failed step keeps its value there, as `fill` keeps a failed bucket's.

[`wrap`](wrap.md) is `(b/bucketize (b/trace (b/step f)))`: `trace` is its
tracing, on its own.

## The monad underneath

Recording the events of a call isn't specific to buckets:
[src/monad/instrument.clj](../src/monad/instrument.clj) has `traced` for
any monad that carries a log (one implementing `monad.writer/MonadWriter`).
`trace` is `traced` on the Bucket monad, with log entries as data
instead of lines of text.

Bucket ideas that are not part of `traced`:
- **Nesting**: traced calls made inside the step nest under it, by depth.
- **Secrets**: arguments and values are recorded redacted.
- **`returning:` notes**: a call that only hands up what a nested traced
  call returned says `(passing previous result)`.

## Before: steps written for bucket

```clojure
(-> (b/grab ann)                  ;; a new bucket holding Ann
    (b/pass signup/check-email)   ;; run each step on the contents; pour its result and logs in
    (b/pass signup/check-age)
    (b/pass signup/create-account)
    (spouts/spill))               ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

## After: with `trace`

Each step traced:

```clojure
(-> (b/grab ann)                              ;; a new bucket holding Ann
    (b/pass (b/trace signup/check-email))     ;; run the traced step; pour its result and trace in
    (b/pass (b/trace signup/check-age))
    (b/pass (b/trace signup/create-account))
    (spouts/spill))                           ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :--> signup/check-email
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- signup/check-email
;;   ... INFO    :--> signup/check-age
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- signup/check-age
;;   ... INFO    :--> signup/create-account
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :<-- signup/create-account
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

The legacy functions, made steps and traced, read the same:

```clojure
(-> (b/grab ann)                                       ;; a new bucket holding Ann
    (b/pass (b/trace (b/step legacy/check-email)))     ;; the plain function as a step, traced
    (b/pass (b/trace (b/step legacy/check-age)))
    (b/pass (b/trace (b/step legacy/create-account)))
    (spouts/spill))                                    ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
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
;;   ... INFO    :--> legacy.signup/create-account
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :<-- legacy.signup/create-account
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

A failed step has no `returning:` line; the error is the bucket's. Cy is
under 18:

```clojure
(-> (b/grab cy)                              ;; a new bucket holding Cy
    (b/pass (b/trace signup/check-email))
    (b/pass (b/trace signup/check-age))      ;; fails: no returning: line
    (b/pass (b/trace signup/create-account)) ;; skipped, with a warning
    (spouts/spill :stdout [:logs]))          ;; print the logs; return the value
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
```

## See also

[`step`](step.md) (a plain function as a step) · [`wrap`](wrap.md)
(`step`, traced, lifted) · [`fill`](fill.md) (trace without changing the
code) · [index](README.md)
