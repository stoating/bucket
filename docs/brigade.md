# `brigade`

`brigade` lines steps up into one step, like a bucket brigade passing a
bucket from hand to hand. You name a process once, then call it, pass it,
or run it over a batch.

## What this page calls

- `legacy/check-email`, `legacy/check-age` and `legacy/create-account`:
  existing code. They take and return a user, print as they go, and throw
  when a check fails.
- `signup/check-email`, `signup/check-age` and `signup/create-account`: the
  same steps written for bucket, logging what they did.
- `b/step`: turns a legacy function into a step, its printed lines as
  logs (see [`step`](step.md)).
- `wrap`: turns a legacy function into a traced step (see [`wrap`](wrap.md)).
- `b/brigade`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/brigade step & more-steps)   ; => a step: value -> bucket
```

Each step takes a plain value and returns a bucket. `brigade` takes no
options, and throws right away when a step isn't a function.

## How `brigade` works

1. **When you build it**, each step is checked to be a function. A mistake
   throws right away, not later when the brigade runs.
2. **When you call it** with a value, the first step is called on it, with
   the same safety net as [`pass`](pass.md): an exception or a non-bucket
   return becomes an error.
3. **Each following step** runs through `pass`: logs pile up in order,
   meta is merged, and once a step fails the rest are skipped, each skip
   logged as a warning.

So `((b/brigade f g h) x)` is `(-> (f x) (b/pass g) (b/pass h))`. The
brigade is itself a step, so it can go in another brigade.

## The monad underneath

`brigade` is **Kleisli composition**: joining two functions
`a -> monad b` and `b -> monad c` into one `a -> monad c`. The generic
version is `monad/>=>`, which composes two steps:

```clojure
(let [check (monad/>=> bucket-monad/instance signup/check-email signup/check-age)]  ;; >=>: one step, check-email then check-age
  (-> (check ann)                                                                   ;; run it on Ann: a new bucket
      (spouts/spill)))                                                 ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}

(let [check (b/brigade signup/check-email signup/check-age)]  ;; brigade: one step, check-email then check-age
  (-> (check ann)                                             ;; run it on Ann: a new bucket
      (spouts/spill)))                           ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
```

The same result. Bucket ideas that are not part of `>=>`:
- **Any number of steps**, not two.
- **The first step is protected.** `>=>` calls it directly, so an
  exception there escapes; a brigade turns it into an error like any other
  step:

```clojure
(defn broken-step [_user]
  (throw (ex-info "mail server offline" {})))

((monad/>=> bucket-monad/instance broken-step signup/create-account) ann)  ;; the first step throws, and so does this
;; throws: ExceptionInfo: mail server offline

(let [check (b/brigade broken-step signup/create-account)]  ;; the same steps, as a brigade
  (-> (check ann)                                           ;; the first step throws: its exception becomes the error
      (spouts/spill)))                         ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   error 1/1 (thrown): ExceptionInfo: mail server offline
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: mail server offline
;;   ...
;;   === Bucket Value ===
;;   nil
```

- **Skips are logged** (the warning above), and **steps are checked when
  the brigade is built**:

```clojure
(b/brigade signup/check-email "check-age")  ;; a string is not a step: throws now, not when run
;; throws: ExceptionInfo: brigade: step 2 is not a function (java.lang.String); a step takes a value and returns a bucket
```

## Before: the legacy code

```clojure
(-> ann
    legacy/check-email
    legacy/check-age
    legacy/create-account)
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann

(-> cy
    legacy/check-email
    legacy/check-age
    legacy/create-account)
;; throws: ExceptionInfo: Cy is under 18
;; prints:
;;   email ok for Cy
```

## After: with `brigade`

Make each legacy function a step with [`step`](step.md) and line them up.
What they print becomes the bucket's log lines, and a throw becomes its
error:

```clojure
(def register-stepped
  (b/brigade (b/step legacy/check-email)       ;; step 1: check-email; what it prints is logged
             (b/step legacy/check-age)         ;; step 2: check-age
             (b/step legacy/create-account)))  ;; step 3: create-account

(-> (register-stepped ann)        ;; run the three steps: one bucket, their printed lines as logs
    (spouts/spill))  ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :creating account for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}

(-> (register-stepped cy)         ;; check-age throws: the exception becomes the error
    (spouts/spill))  ;; print the bucket; return its value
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

These are the same logs as `signup/register`'s, the steps written for
bucket (see below). To see each call as well, wrap the legacy functions
instead: [`wrap`](wrap.md) makes each a step and traces it:

```clojure
(def register-legacy
  (b/brigade (wrap legacy/check-email)       ;; step 1: check-email, traced
             (wrap legacy/check-age)         ;; step 2: check-age, traced
             (wrap legacy/create-account)))  ;; step 3: create-account, traced

(-> (register-legacy ann)         ;; run the three steps: one bucket, three traces
    (spouts/spill))  ;; print the bucket; return its value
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

(-> (register-legacy cy)          ;; check-age throws: the exception becomes the error
    (spouts/spill))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :    args: [{:name "Cy", :email "cy@example.com", :age 15}]
;;   ... INFO    :    email ok for Cy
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

## In code written for bucket

`signup/register` is
`(b/brigade signup/check-email signup/check-age signup/create-account)`.
Brigades nest, so a bigger process can build on it:

```clojure
(defn send-welcome [user]
  (-> (b/grab (assoc user :welcomed? true))                ;; a new bucket holding the welcomed user
      (log/info (str "sent welcome to " (:email user)))))  ;; with a log line

(def onboard (b/brigade signup/register send-welcome))  ;; a brigade inside a brigade

(-> (onboard dee)                 ;; check, create, welcome: one bucket
    (spouts/spill))  ;; print the bucket; return its value
;; => {:name "Dee",
;;     :email "dee@example.com",
;;     :age 52,
;;     :active? true,
;;     :welcomed? true}
;; prints:
;;   ... INFO    :email ok for Dee
;;   ... INFO    :age ok for Dee
;;   ... INFO    :creating account for Dee
;;   ... INFO    :sent welcome to dee@example.com
;;   === Bucket Value ===
;;   {:name "Dee",
;;    :email "dee@example.com",
;;    :age 52,
;;    :active? true,
;;    :welcomed? true}

(-> (onboard bob)                 ;; check-email fails: every later step is skipped, with a warning
    (spouts/spill))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped pass signup/check-age: the bucket has 1 error
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   ... WARNING :skipped pass docs.page.brigade/send-welcome: the bucket has 1 error
;;   error 1/1 (reported): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

Steps written for bucket are already steps, so they need no `step`.
`wrap` works on them too: making a step of a step changes nothing, so all
it adds is the trace, the function called, its arguments and what it
returned. That is why `wrap` fits either kind of code: on a legacy function
it also makes the step, on a step written for bucket it only traces:

```clojure
(def register-traced
  (b/brigade (wrap signup/check-email)       ;; already a step: wrap only adds the trace
             (wrap signup/check-age)
             (wrap signup/create-account)))

(-> (register-traced ann)         ;; run the three steps: one bucket, three traces around their own logs
    (spouts/spill))  ;; print the bucket; return its value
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

The same trace as `register-legacy` above, but for the namespace in the
names: `step` is what legacy code needs to become a step, and `wrap` puts
the trace on either kind.

## See also

[`pass`](pass.md) · [`gather-with`](gather-with.md) runs a brigade over a
batch · [index](README.md)
