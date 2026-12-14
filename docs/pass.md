# `pass`

`pass` runs the next step of a job on the value inside a bucket. A step is
a function that takes a plain value and returns a bucket. The bucket carries
everything the steps logged and every error, from one step to the next.

## What this page calls

- `legacy/check-email`, `legacy/check-age` and `legacy/create-account`:
  existing code. They take and return a user, print as they go, and throw
  when a check fails.
- `signup/check-email`, `signup/check-age` and `signup/create-account`: the
  same steps written for bucket. They return a bucket and log what they
  did.
- `wrap`: turns a legacy function into a step (see [`wrap`](wrap.md)).
- `b/grab`: puts the first value in a bucket (see [`grab`](grab.md)).
- `b/pass`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value. Every example ends with it, so you see all that the bucket
  holds.

## Signature and options

```clojure no-run
(b/pass bucket step & options)   ; => the bucket, continued with step's result
```

`step` takes the value and returns a bucket. Options come after it, in
pairs:

| Option | Default | What it does |
|---|---|---|
| `:meta` | `:merge` | How the bucket's meta and the step's combine: `:merge` (later meta wins), `:take-first`, `:take-last`, `[:take-if pred]` (the first meta `pred` accepts), or a function of the vector of metas. |
| `:on-failure` | `:skip` | What to do when the bucket already failed. `:skip` doesn't call the step; `:continue` calls it on the current value anyway, keeping the errors; `[:continue-if pred]` continues only when `(pred errors)` is truthy. |
| `:log-skip?` | `true` | Log a `:warning` when the step is skipped. |

## How `pass` works

`(b/pass bucket step)` does this:

1. **Did the bucket already fail?** If it has errors, `step` is not called.
   The bucket is returned as it is, plus a `:warning` log line that names
   the step: `skipped pass signup/create-account: the bucket has 1 error`.
2. **Run the step on the contents.** The step gets the bucket's value,
   never the bucket itself, and returns a small bucket of its own: its
   result, its log lines, its errors. A safety net catches a step that
   throws, or returns something that isn't a bucket: that becomes an
   error. Nothing escapes as an exception.
3. **Pour the step's bucket in.** Its value replaces the contents, its
   errors are added, its logs go after the ones already there, and its
   meta is merged in. Then the step's bucket is thrown away.

The bucket stays where it is the whole time. It keeps its `:id` and
`:name`, so a chain of steps is one bucket from start to end, and each
step does its work on what's inside. This is what sets `pass` apart from
[`stir-in`](stir-in.md): `stir-in` runs a plain function on the contents
and puts the result back in, while `pass` runs a step and pours the whole
bucket it returns, logs and errors too, into yours.

Name a bucket and the name survives the whole chain:

```clojure
(-> (b/grab ann :name "signup-ann")                 ;; a new bucket named signup-ann, holding Ann
    (b/pass signup/check-email)                     ;; run check-email on the contents (Ann); pour its result and logs into signup-ann
    (b/pass signup/check-age)                       ;; run check-age on the contents; pour its result and logs into signup-ann
    (b/pass signup/create-account)                  ;; run create-account on the contents; pour its result and logs into signup-ann
    (spouts/spill :out :stdout :name-out :stdout))  ;; print signup-ann, its name first; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   === Bucket Name ===
;;   "signup-ann"
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :created account for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

So the output of a chain is the logs of every step in order, then any
errors, then the value of the last step.

Options:
- `:meta`: how the step's meta combines with the bucket's: `:merge`
  (default, the step's keys win), `:take-first`, `:take-last`,
  `[:take-if pred]` or a function.
- `:on-failure`: `:skip` (default), `:continue` (call the step even after a
  failure, keeping the errors) or `[:continue-if pred]`.
- `:log-skip?`: log the skip warning (default `true`).

## The monad underneath

`pass` is the monad operation **bind**. The generic version is
`monad/bind`, from [src/monad.clj](../src/monad.clj): it takes a monad
instance first, then the monadic value and the step. With the bare Bucket
instance, `bucket-monad/instance`, it runs on buckets:

```clojure
(let [user (b/grab ann)                                                    ;; a new bucket holding Ann
      checked (monad/bind bucket-monad/instance user signup/check-email)]  ;; bind: run check-email on the contents; pour its result and logs into user
  (spouts/spill checked :out :stdout))                                     ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :email ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}

(-> (b/grab ann)                  ;; a new bucket holding Ann
    (b/pass signup/check-email)   ;; run check-email on the contents; pour its result and logs into this bucket
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :email ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
```

On a success the two give the same bucket. The differences show up once
something fails:

```clojure
(let [user (b/grab cy)                                                               ;; a new bucket holding Cy
      email-checked (monad/bind bucket-monad/instance user signup/check-email)       ;; run check-email on the contents; pour its result and logs in
      age-checked (monad/bind bucket-monad/instance email-checked signup/check-age)  ;; run check-age on the contents: it fails; its error is poured in
      created (monad/bind bucket-monad/instance age-checked signup/create-account)]  ;; failed: skipped, bucket unchanged
  (spouts/spill created :out :stdout))                                               ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :email ok for Cy
;;   error 1/1 (reported): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil

(-> (b/grab cy)                     ;; a new bucket holding Cy
    (b/pass signup/check-email)     ;; run check-email on the contents; pour its result and logs in
    (b/pass signup/check-age)       ;; run check-age on the contents: it fails; its error is poured in
    (b/pass signup/create-account)  ;; failed: skipped, with a warning
    (spouts/spill :out :stdout))    ;; print the bucket; return its value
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

The bind version skips `signup/create-account` silently; `pass` logs a
warning for it. Pass `:log-skip? false` and `pass` is plain bind again: the
same chain prints exactly what `monad/bind` printed, with no warning:

```clojure
(-> (b/grab cy)                                      ;; a new bucket holding Cy
    (b/pass signup/check-email)                      ;; run check-email on the contents; pour its result and logs in
    (b/pass signup/check-age)                        ;; run check-age on the contents: it fails; its error is poured in
    (b/pass signup/create-account :log-skip? false)  ;; failed: skipped, silently
    (spouts/spill :out :stdout))                     ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :email ok for Cy
;;   error 1/1 (reported): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil
```

A failed bucket then comes out of `pass` exactly as it went in:

```clojure
(let [failed (signup/register cy)]                                    ;; a failed bucket
  (= failed (b/pass failed signup/create-account :log-skip? false)))  ;; skipped silently: the same bucket back
;; => true
```

Bucket ideas that are not part of bind itself:
- **A skipped step is logged.** The monad laws want a failed value to pass
  through untouched, so the bare instance skips silently. `pass` adds a
  warning, so the log tells you which steps never ran.
  Pass `:log-skip? false` to get plain bind back: the failed bucket comes
  out exactly as it went in. Binding `bucket.core.step/*log-skips?*` to
  `false` does the same for a whole block of code.
- **Options.** `:on-failure` can run a step on a failed bucket, and `:meta`
  says how meta combines. Plain bind has neither.
- Both versions catch exceptions and reject non-bucket returns. That is in
  the Bucket instance itself: failures never escape a bucket as exceptions.

## Before: the legacy code

The legacy code signs a user up in three calls. It prints along the way and
returns a plain map:

```clojure
(-> ann
    legacy/check-email
    legacy/check-age
    legacy/create-account)
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   creating account for Ann
```

With a user under 18, it throws. The caller sees one exception and nothing
about what ran before it:

```clojure
(-> cy
    legacy/check-email
    legacy/check-age
    legacy/create-account)
;; throws: ExceptionInfo: Cy is under 18
```

## After: with `pass`

Wrap each legacy function to make it a step, and pass the bucket through
them. The legacy code itself doesn't change:

```clojure
(-> (b/grab ann)                           ;; a new bucket holding Ann
    (b/pass (wrap legacy/check-email))     ;; run check-email on the contents, traced; pour its result and trace in
    (b/pass (wrap legacy/check-age))       ;; run check-age on the contents, traced; pour its result and trace in
    (b/pass (wrap legacy/create-account))  ;; run create-account on the contents, traced; pour its result and trace in
    (spouts/spill :out :stdout))           ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- legacy.signup/check-email
;;   ... INFO    :--> legacy.signup/check-age
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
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

Each call is in the logs: the `-->` line when it starts, its arguments,
what it printed, what it returned, and the `<--` line when it ends. Now a
user under 18:

```clojure
(-> (b/grab cy)                            ;; a new bucket holding Cy
    (b/pass (wrap legacy/check-email))     ;; run check-email on the contents, traced; pour its result and trace in
    (b/pass (wrap legacy/check-age))       ;; run check-age on the contents: it throws; the exception is poured in as the error
    (b/pass (wrap legacy/create-account))  ;; failed: skipped, with a warning
    (spouts/spill :out :stdout))           ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :    args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :    returning: {:name "Cy", :email "cy@example.com", :age 15}
;;   ... INFO    :<-- legacy.signup/check-email
;;   ... INFO    :--> legacy.signup/check-age
;;   ... INFO    :    args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :<-- legacy.signup/check-age
;;   ... WARNING :skipped pass legacy.signup/create-account: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil
```

Nothing was thrown. The bucket holds the trace up to the failure, the step
that never ran, and the exception as its error. The value is `nil` because
the job didn't finish.

## In code written for bucket

Steps written for bucket chain directly and log in their own words. With
`:on-failure :continue`, a step runs even after a failure. Here it records
an audit line:

```clojure
(defn audit [user]
  (b/grab user :logs (log/log [] "audited")))  ;; a new bucket: the same user, one log line

(-> (b/grab cy)                           ;; a new bucket holding Cy
    (b/pass signup/check-email)           ;; run check-email on the contents; pour its result and logs in
    (b/pass signup/check-age)             ;; run check-age on the contents: it fails; its error is poured in
    (b/pass audit :on-failure :continue)  ;; failed, but run audit on the contents anyway; pour its logs in; the error stays
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :email ok for Cy
;;   ... INFO    :audited
;;   error 1/1 (reported): ExceptionInfo: Cy is under 18
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil
```

## See also

[`stir-in`](stir-in.md) for plain functions · [`brigade`](brigade.md) to
name a chain of steps · [`recover`](recover.md) to handle a failure ·
[index](README.md)
