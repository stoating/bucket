# `step`

`step` turns a plain function into a step: a function that takes a value
and returns a bucket. What the function returns becomes the value, what it
prints becomes log lines, and what it throws becomes the error. The
function itself doesn't change.

A function made a step behaves like the same function written for bucket,
so legacy code and new code can sit in one pipeline and read the same in
the logs.

## What this page calls

- `legacy/check-email`, `legacy/check-age`, `legacy/create-account`:
  existing code. They take and return a user, print what passed, and throw
  when a check fails.
- `signup/check-email`, `signup/check-age`, `signup/create-account`: the
  same steps written for bucket. They log what passed and return a failed
  bucket when a check fails.
- `b/grab`: puts the first value in a bucket (see [`grab`](grab.md)).
- `b/pass`: runs a step on the value (see [`pass`](pass.md)).
- `b/brigade`: lines steps up into one (see [`brigade`](brigade.md)).
- `b/step`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/step f & options)   ; => a step: (fn [& args] bucket)
```

Options come after `f`, in pairs:

| Option | Default | What it does |
|---|---|---|
| `:capture-stdout?` | `true` | Record what `f` prints as log lines; `false` lets it through to the terminal. |
| `:throw-if` | none | A predicate on the exception: when it returns truthy, the exception propagates; otherwise it becomes the error, as with every bucket operation. `any?` lets every exception through. |
| `:record-fn` | `(record/standard)` | What is kept of each printed line: a recording function (see [Logging](logging.md#what-is-recorded-recording-functions)). Secrets are redacted after it, whatever it returns. |
| `:fn-name` | from `f` | The name the printed lines are recorded under. By default `f`'s `:name` metadata, or a name rebuilt from its class. |
| `:unwrap-secrets?` | `false` | Whether `f` gets the real text of values marked with `secret/mark`. With `false`, `f` receives them still marked (a `Secret` that prints as `<redacted>`), so nothing can leak. With `true`, `f` receives the plain values (inside maps, vectors, sets and lists too), for plain functions that use a secret, such as an HTTP client. The logs never show the secret either way: while `f` runs, its text is hidden from every log line and error message. What `f` returns is not hidden, so don't return or keep the secret in the value. |

## How `step` works

Calling the step with arguments:

1. **Call `(f arg ...)`**, with what it prints captured. Marked arguments
   reach it still marked, unless `:unwrap-secrets? true`.
2. **Make a bucket**: the value `f` returned, or, if it threw, a failed
   bucket with the exception as a `thrown` error. A bucket `f` returns is
   used as it is, so making a step of a step changes nothing.
3. **Put the printed lines first in its logs**, one entry each, at the
   current depth, as the recording function keeps them.

There is no trace: no `-->`, `args:`, `returning:` or `<--` lines.
[`trace`](trace.md) adds them to any step, and [`wrap`](wrap.md) is
`(b/bucketize (b/trace (b/step f)))`.

Compare [`bucketize`](bucketize.md), which lifts a function to take
buckets and leaves what it prints on the terminal (lift a step,
`(b/bucketize (b/step f))`, to have both), and
[`stir-in`](stir-in.md), which applies a function to a bucket's value.

## The monad underneath

A step is a Kleisli arrow: a function from a value to a monadic value.
[src/monad.clj](../src/monad.clj) makes one from a plain function with
`monad/arr`, which is `pure` after `f`, and
[src/monad/error.clj](../src/monad/error.clj) with `monad.error/attempting`,
which also turns a throw into `throw-error`:

```clojure
(-> ((monad.error/attempting bucket-monad/instance legacy/check-age) cy)  ;; attempting: the exception becomes the error
    (spouts/spill))                                                      ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (thrown): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil

(-> ((b/step legacy/check-age) cy)  ;; the same, as a step
    (spouts/spill))                 ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (thrown): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil
```

The same on a failure. On a success, only the step keeps what was printed:

```clojure
(-> ((monad.error/attempting bucket-monad/instance legacy/check-age) ann)  ;; attempting: the printed line goes to the terminal
    (spouts/spill))                                                       ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   age ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}

(-> ((b/step legacy/check-age) ann)  ;; the printed line is a log line
    (spouts/spill))                  ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :age ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
```

Bucket ideas that are not part of the arrow:
- **Printed lines become log lines.** Printing isn't part of any monad;
  the step captures it and records it as the monad's log.
- **A bucket returned is joined**, so `(b/step signup/check-age)` is the
  same step as `signup/check-age`.

## Before: the legacy code

```clojure
(-> cy
    legacy/check-email
    legacy/check-age
    legacy/create-account)
;; throws: ExceptionInfo: Cy is under 18
;; prints:
;;   email ok for Cy
```

## After: with `step`

Made steps, the legacy functions run in a pipeline like the steps written
for bucket:

```clojure
(-> (b/grab cy)                                ;; a new bucket holding Cy
    (b/pass (b/step legacy/check-email))       ;; run check-email on the contents; its printed line is a log line
    (b/pass (b/step legacy/check-age))         ;; run check-age: it throws; the exception is the error
    (b/pass (b/step legacy/create-account))    ;; failed: skipped, with a warning
    (spouts/spill))                            ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :email ok for Cy
;;   ... WARNING :skipped pass legacy.signup/create-account: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil

(-> (b/grab cy)                     ;; the same with the steps written for bucket
    (b/pass signup/check-email)
    (b/pass signup/check-age)
    (b/pass signup/create-account)
    (spouts/spill))
;; => nil
;; prints:
;;   ... INFO    :email ok for Cy
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   error 1/1 (reported): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil
```

The same lines. The error kind differs, and says something true: the
legacy code threw, the step written for bucket returned its error.

Steps made this way line up with [`brigade`](brigade.md) like any others:

```clojure
(def register (b/brigade (b/step legacy/check-email)    ;; the legacy functions, as steps, in one step
                         (b/step legacy/check-age)
                         (b/step legacy/create-account)))

(-> (register ann)  ;; register Ann: a bucket with what was printed as its logs
    (spouts/spill))  ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

To trace the calls as well, put [`trace`](trace.md) around each step:
`(b/trace (b/step legacy/check-email))`.

## See also

[`trace`](trace.md) · [`wrap`](wrap.md) · [`bucketize`](bucketize.md) · [`stir-in`](stir-in.md) ·
[`brigade`](brigade.md) · [index](README.md)
