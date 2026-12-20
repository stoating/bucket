# Legacy and bucket code, side by side

The same job, written twice, put through bucket's functions one way after
another, so you can see how each behaves with each kind of code and what
ends up in the bucket. Every example prints the whole bucket with
[`spill`](spill.md).

## The two kinds of code

- **Legacy code**, `legacy.signup` (aliased `legacy`): plain functions.
  `check-email`, `check-age` and `create-account` take a user and return
  it, *print* what passed (`email ok for Ann`), and *throw* when a check
  fails. `register` calls the three in turn.
- **Code written for bucket**, `signup`: the same steps, each returning a
  bucket. They *log* what passed, in the same words, and *return* a failed
  bucket when a check fails, with the same exception as a value. `register`
  is the three lined up with [`brigade`](brigade.md).

Ann passes every check; Cy, who is 15, fails `check-age`.

## grab, pass, spill

[`pass`](pass.md) runs a *step*, a function returning a bucket, on the
value, and pours the bucket it returns in.

**Legacy code as it is** isn't a step: it returns a plain value, which
`pass` refuses. The bucket fails with a misuse error, after the function
already ran and printed:

```clojure
(-> (b/grab ann)
    (b/pass legacy/check-email)    ;; returns a user, not a bucket
    (spouts/spill))
;; => nil
;; prints:
;;   email ok for Ann
;;   error 1/1 (misuse): pass: legacy.signup/check-email returned clojure.lang.PersistentArrayMap, not a bucket. A step must return a bucket: make a plain function a step with b/step or b/wrap
;;   === Bucket Value ===
;;   nil
```

**Legacy code made a step**, with [`step`](step.md): what it prints becomes
log lines, and what it throws becomes the error:

```clojure
(-> (b/grab ann)
    (b/pass (b/step legacy/check-email))
    (b/pass (b/step legacy/check-age))
    (b/pass (b/step legacy/create-account))
    (spouts/spill))
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}

(-> (b/grab cy)
    (b/pass (b/step legacy/check-email))
    (b/pass (b/step legacy/check-age))       ;; throws: the exception is the error
    (b/pass (b/step legacy/create-account))  ;; skipped
    (spouts/spill))
;; => nil
;; prints:
;;   ... INFO    :email ok for Cy
;;   ... WARNING :skipped pass legacy.signup/create-account: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: Cy is under 18
;;   ex-data: {:name "Cy", :age 15}
;;   stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil
```

**Code written for bucket** is already a step. The logs are the same lines;
the error is `reported` rather than `thrown`, since the step returned it:

```clojure
(-> (b/grab ann)
    (b/pass signup/check-email)
    (b/pass signup/check-age)
    (b/pass signup/create-account)
    (spouts/spill))
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}

(-> (b/grab cy)
    (b/pass signup/check-email)
    (b/pass signup/check-age)                ;; returns a failed bucket
    (b/pass signup/create-account)           ;; skipped
    (spouts/spill))
;; => nil
;; prints:
;;   ... INFO    :email ok for Cy
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   error 1/1 (reported): ExceptionInfo: Cy is under 18
;;   ex-data: {:name "Cy", :age 15}
;;   stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil
```

**Traced.** [`wrap`](wrap.md) traces either kind, so you don't need to
know which you have: it makes the function a step, which changes nothing
for one that already is, and traces it. Marked secrets reach either kind
still marked, unless you ask for `:unwrap-secrets? true`. The two print the
same trace, but for the namespace in the names:

```clojure
(-> (b/grab ann)
    (b/pass (wrap legacy/check-email))
    (b/pass (wrap legacy/check-age))
    (b/pass (wrap legacy/create-account))
    (spouts/spill))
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

(-> (b/grab ann)
    (b/pass (wrap signup/check-email))
    (b/pass (wrap signup/check-age))
    (b/pass (wrap signup/create-account))
    (spouts/spill))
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

`(wrap f)` is `(b/bucketize (b/trace (b/step f)))`. In `pass`, which hands
each step a plain value, `(b/trace (b/step f))` prints the same, and
`(b/trace signup/check-email)` the same as `(wrap signup/check-email)`.

| Step given to `pass` | Legacy code | Code written for bucket |
|---|---|---|
| the function as it is | misuse error: not a step | its logs |
| `(b/step f)` | what it printed, as logs | its logs (unchanged) |
| `(wrap f)` | traced, with what it printed | traced, with its logs |

## grab, stir-in, spill

[`stir-in`](stir-in.md) applies a *plain* function to the value and puts
what it returns back in. It records nothing itself.

**Legacy code** fits: the value goes through. What the functions print goes
straight to the terminal, before the bucket is printed, and the logs stay
empty:

```clojure
(-> (b/grab ann)
    (b/stir-in legacy/check-email)
    (b/stir-in legacy/check-age)
    (b/stir-in legacy/create-account)
    (spouts/spill))
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

A throw is still caught: it becomes the error, and the rest is skipped:

```clojure
(-> (b/grab cy)
    (b/stir-in legacy/check-email)
    (b/stir-in legacy/check-age)             ;; throws: the exception is the error
    (b/stir-in legacy/create-account)        ;; skipped
    (spouts/spill))
;; => nil
;; prints:
;;   email ok for Cy
;;   ... WARNING :skipped stir-in legacy.signup/create-account: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: Cy is under 18
;;   ex-data: {:name "Cy", :age 15}
;;   stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil
```

**Code written for bucket** doesn't fit: its bucket becomes the *value*, a
bucket inside the bucket, and its logs and errors stay inside it. The next
step gets that bucket instead of the user:

```clojure
(-> (b/grab ann)
    (b/stir-in signup/check-email)           ;; the value is now a bucket
    :value
    b/bucket?)
;; => true
```

[`consolidate`](consolidate.md) flattens it, which is what `pass` does in
one go:

```clojure
(-> (b/grab ann)
    (b/stir-in signup/check-email)
    b/consolidate                            ;; the inner bucket's value and logs, poured in
    (spouts/spill))
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :email ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
```

The same happens to a legacy function made a step: `(b/stir-in (b/step
f))` nests too. Steps go in `pass`, plain functions in `stir-in`.

| Function given to `stir-in` | Legacy code | Code written for bucket |
|---|---|---|
| the function as it is | value through; prints to the terminal | a bucket in the bucket |
| `(b/step f)` | a bucket in the bucket | a bucket in the bucket |

## pass with step, or stir-in?

Both run a legacy function on the bucket's value, and both give the same
value. They differ in what the function must return and what happens to
everything else:

| | `(b/stir-in f)` | `(b/pass (b/step f))` | `(b/pass f)` |
|---|---|---|---|
| `f` returns | a plain value | a plain value (`step` makes it a bucket) | a bucket |
| the value becomes | what `f` returned | what `f` returned | the returned bucket's value |
| what `f` prints | goes to the terminal, as it happens | becomes the bucket's log lines | (`f` logs instead of printing) |
| an exception | becomes the error | becomes the error | becomes the error |
| a returned bucket | is nested, as the value | is poured in: its logs, errors, value | is poured in |
| marked secrets | reach `f` still marked | reach `f` still marked, unless `:unwrap-secrets? true` | reach `f` still marked |
| in monad terms | `fmap` | `bind` on a lifted function | `bind` |

So `stir-in` is for plain functions whose output you don't need in the
bucket: a calculation, a format, a lookup. `(b/pass (b/step f))` is for
plain functions whose output you want in the logs, or that may return a
bucket. On a function that prints nothing and never returns a bucket, the
two give the same bucket.

The same legacy function both ways, side by side:

```clojure
(-> (b/grab ann)
    (b/stir-in legacy/check-email)           ;; printed straight to the terminal
    (spouts/spill))
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   email ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}

(-> (b/grab ann)
    (b/pass (b/step legacy/check-email))     ;; printed into the logs
    (spouts/spill))
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :email ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
```

The value is the same. The difference is the line `email ok for Ann`:
with `stir-in` it was printed as `check-email` ran and isn't in the bucket;
with `pass` and `step` it is one of the bucket's logs (`INFO`), kept with
the value, in order, and in whatever `spill` writes to a file.

`pass` without `step` refuses a plain function: the step must return a
bucket.

```clojure
(-> (b/grab ann)
    (b/pass legacy/check-email)              ;; returns a map, not a bucket
    (spouts/spill))
;; => nil
;; prints:
;;   email ok for Ann
;;   error 1/1 (misuse): pass: legacy.signup/check-email returned clojure.lang.PersistentArrayMap, not a bucket. A step must return a bucket: make a plain function a step with b/step or b/wrap
;;   === Bucket Value ===
;;   nil
```

## trace! and fill

[`fill`](fill.md) calls a function, untouched, and fills a new bucket with
what happened: its value, or its error, and what it printed. Each call to
a [traced](trace-vars.md) function made along the way is traced. So `fill`
is [`step`](step.md) when nothing is traced, and `step` with `wrap`'s
trace on each traced call when something is.

**Legacy code, not traced**: `fill` records what was printed, nothing
more, exactly as `(b/step legacy/register)` would:

```clojure
(-> (b/fill legacy/register ann)
    (spouts/spill))
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

**Legacy code, traced**: every call inside is traced, nested as it was
made. The code doesn't change, and outside `fill` it behaves as before:

```clojure
(b/trace! 'legacy.signup)  ;; record calls to legacy.signup's functions, inside fill

(-> (b/fill legacy/register ann)
    (spouts/spill))
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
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
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}

(-> (b/fill legacy/register cy)
    (spouts/spill))
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :    --> legacy.signup/check-email
;;   ... INFO    :        args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :        email ok for Cy
;;   ... INFO    :        returning: {:name "Cy", :email "cy@example.com", :age 15}
;;   ... INFO    :    <-- legacy.signup/check-email (legacy.signup/register)
;;   ... INFO    :    --> legacy.signup/check-age
;;   ... INFO    :        args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... ERROR   :        threw ExceptionInfo: Cy is under 18
;;   ... INFO    :    <-- legacy.signup/check-age (legacy.signup/register, threw)
;;   ... INFO    :<-- legacy.signup/register (threw)
;;   error 1/1 (thrown): ExceptionInfo: Cy is under 18
;;   ex-data: {:name "Cy", :age 15}
;;   stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...
;;   === Bucket Value ===
;;   nil

(b/untrace!)  ;; stop recording
```

**Code written for bucket, not traced**: the bucket `register` returns is
poured in, so its logs and errors are the new bucket's:

```clojure
(-> (b/fill signup/register ann)
    (spouts/spill))
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

**Code written for bucket, traced**: `register` is traced, with its
logs inside the call. Its steps aren't: `register` is `brigade` over the
step functions themselves, taken when it was defined, not through their
names, so it never calls the traced versions:

```clojure
(b/trace! 'signup)  ;; record calls to signup's functions, inside fill

(-> (b/fill signup/register ann)
    (spouts/spill))
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :--> signup/register
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :<-- signup/register
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

A chain written in place calls the steps through their names, so each is
traced, as `trace` traces them:

```clojure
(-> (b/fill (fn []
              (-> (b/grab ann)
                  (b/pass signup/check-email)
                  (b/pass signup/check-age)
                  (b/pass signup/create-account))))
    (spouts/spill))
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

(b/untrace!)  ;; stop recording
```

| Called through `fill` | Legacy code | Code written for bucket |
|---|---|---|
| not traced | what it printed, as logs | its bucket, poured in |
| traced | every call traced | every call by name traced, with its logs |

## See also

[`pass`](pass.md) · [`stir-in`](stir-in.md) · [`step`](step.md) ·
[`trace`](trace.md) · [`wrap`](wrap.md) · [`fill`](fill.md) ·
[`trace!`](trace-vars.md) · [index](README.md)
