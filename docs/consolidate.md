# `consolidate`

`consolidate` flattens a bucket whose value is another bucket into one
bucket.

## What this page calls

- `legacy/check-email`: existing code. It returns the user when they have
  an email, and throws when they don't.
- `wrap`: turns a legacy function into one that returns a bucket (see
  [`wrap`](wrap.md)).
- `b/grab`, `b/stir-in`: put a value in a bucket, apply a function to it
  (see [`grab`](grab.md), [`stir-in`](stir-in.md)).
- `b/consolidate`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/consolidate bucket & options)   ; => a bucket; bucket's value must be a bucket
```

Options come after the bucket, in pairs:

| Option | Default | What it does |
|---|---|---|
| `:meta` | `:merge` | How the outer and inner metas combine: `:merge` (later meta wins), `:take-first`, `:take-last`, `[:take-if pred]` (the first meta `pred` accepts), or a function of the vector of metas. |

## How `consolidate` works

1. **Did the outer bucket fail?** Then it is returned as it is.
2. **Is the value a bucket?** If not, the result fails with an error
   saying so. Nothing is thrown.
3. **Take the inside out**: the inner bucket's value and errors become the
   outer bucket's, the inner logs are added after the outer ones, and the
   two metas merge (`:meta` chooses how). The outer bucket's id and name
   are kept.

## The monad underneath

`consolidate` is the monad operation **join**. In
[src/monad.clj](../src/monad.clj) it is bind with `identity` as the step:
`(bind m mmv identity)`. The generic version is `monad/join`:

```clojure
(let [nested (b/grab (b/grab "Ann"))]            ;; a bucket whose value is a bucket holding "Ann"
  (-> (monad/join bucket-monad/instance nested)  ;; join: the inner bucket's value, in the outer bucket
      (spouts/spill :out :stdout)))              ;; print the bucket; return its value
;; => "Ann"
;; prints:
;;   === Bucket Value ===
;;   "Ann"

(-> (b/grab (b/grab "Ann"))       ;; a bucket whose value is a bucket holding "Ann"
    (b/consolidate)               ;; pour the inner bucket into this one
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => "Ann"
;; prints:
;;   === Bucket Value ===
;;   "Ann"
```

The same on a bucket of a bucket. On a value that isn't a bucket:

```clojure
(let [flat (b/grab "Ann")]                     ;; a bucket holding a string, not a bucket
  (-> (monad/join bucket-monad/instance flat)  ;; join: fails
      (spouts/spill :out :stdout)))            ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (misuse): bind: the step must return a bucket (use grab), but it returned java.lang.String
;;   === Bucket Value ===
;;   nil

(-> (b/grab "Ann")                ;; a bucket holding a string, not a bucket
    (b/consolidate)               ;; fails, saying why
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (misuse): consolidate: the value must be a bucket, but it is java.lang.String
;;   === Bucket Value ===
;;   nil
```

Bucket ideas that are not part of join:
- **The error says what went wrong in your terms.** The generic join only
  knows it called a step (`identity`) that didn't return a bucket; the
  bucket version names `consolidate` and what the value was.
- **`:meta`** chooses how the outer and inner meta combine.

## Before: the legacy code

```clojure
(legacy/check-email ann)
;; => {:name "Ann", :email "ann@example.com", :age 34}
```

## After: with `consolidate`

A bucket in a bucket usually happens by accident: a function that returns
a bucket is applied with [`stir-in`](stir-in.md), which puts whatever the
function returns in as the value:

```clojure
(-> (b/grab ann)                           ;; a new bucket holding Ann
    (b/stir-in (wrap legacy/check-email))  ;; run the wrapped check-email on the contents; put its whole bucket back in as the value
    (spouts/spill :out :stdout))           ;; print the bucket; return its value
;; prints:
;;   === Bucket Value ===
;;   {:id "...",
;;    :meta {},
;;    :value {:name "Ann", :email "ann@example.com", :age 34},
;;    :logs
;;    [{:depth 0,
;;      :time ...,
;;      :level :info,
;;      :value "--> legacy.signup/check-email",
;;      :call {:event :enter, :fn "legacy.signup/check-email"}}
;;     {:depth 1,
;;      :time ...,
;;      :level :info,
;;      :value
;;      "args: [{:name \"Ann\", :email \"ann@example.com\", :age 34}]"}
;;     {:depth 1,
;;      :time ...,
;;      :level :info,
;;      :value
;;      "returning: {:name \"Ann\", :email \"ann@example.com\", :age 34}"}
;;     {:depth 0,
;;      :time ...,
;;      :level :info,
;;      :value "<-- legacy.signup/check-email",
;;      :call {:event :exit, :fn "legacy.signup/check-email"}}],
;;    :errors []}
```

The outer bucket has no logs, and its value is the whole wrapped call,
logs and all. `consolidate` brings the inner bucket's logs and value up
into the outer bucket:

```clojure
(-> (b/grab ann)                           ;; a new bucket holding Ann
    (b/stir-in (wrap legacy/check-email))  ;; run the wrapped check-email on the contents; put its whole bucket back in as the value
    b/consolidate                          ;; pour the inner bucket (value and logs) into this one
    (spouts/spill :out :stdout))           ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- legacy.signup/check-email
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
```

[`pass`](pass.md) does both in one go: it is `stir-in` followed by
`consolidate`. A failure inside comes up the same way:

```clojure
(-> (b/grab bob)                           ;; a new bucket holding Bob
    (b/stir-in (wrap legacy/check-email))  ;; run the wrapped check-email on the contents; put its whole bucket back in as the value
    b/consolidate                          ;; pour the inner bucket (error and logs) into this one
    (spouts/spill :out :stdout))           ;; print the bucket; return its value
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

## See also

[`pass`](pass.md) · [`stir-in`](stir-in.md) · [index](README.md)
