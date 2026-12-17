# `with-tracing`

`with-tracing` traces some functions for the length of one call, then
undoes it, even if the call throws. Use it to look inside code for one
investigation, or one test, and leave everything as it was.

## What this page calls

- `legacy/register`, `legacy/register-all`, `legacy/check-age`: existing
  code. `register` checks a user (with `check-age`, among others) and
  creates their account, printing as it goes; `register-all` does it for
  each user.
- `b/with-tracing`: the function this page is about.
- `b/fill`: calls a function and records the traced calls it makes (see
  [`fill`](fill.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/with-tracing targets thunk)   ; => what thunk returns
```

`targets` is a vector of vars and namespaces, as for
[`trace!`](trace-vars.md); `thunk` is a function of no arguments. No
options.

## How `with-tracing` works

1. **Trace the targets** (vars or namespaces, as for
   [`trace!`](trace-vars.md)), remembering which were newly traced.
2. **Call the function** of no arguments.
3. **Untrace** what step 1 traced, in a `finally`, so it happens even
   when the function throws. Targets that were already traced stay
   traced.
4. **Return** what the function returned.

## Before: the legacy code

```clojure
(legacy/register dee)
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   email ok for Dee
;;   age ok for Dee
;;   creating account for Dee
```

## After: with `with-tracing`

```clojure
(b/with-tracing ['legacy.signup]  ;; trace legacy.signup while this runs
  (fn []
    (-> (b/fill legacy/register dee)    ;; call register: a new bucket with every traced call
        (spouts/spill))))  ;; print the bucket; return its value
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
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
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}
```

Afterwards nothing is traced, so a `fill` records only the value and the
printed output:

```clojure
(-> (b/fill legacy/register dee)  ;; nothing traced now: only the value and output
    (spouts/spill))  ;; print the bucket; return its value
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   ... INFO    :email ok for Dee
;;   ... INFO    :age ok for Dee
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}
```

## In code written for bucket

In tests, scope the tracing to the test so it never leaks into other
tests:

```clojure
(defn traced [targets f & args]
  (b/with-tracing targets            ;; trace the targets while this runs
    (fn [] (apply b/fill f args))))  ;; call f: a new bucket with every traced call

(-> (traced [#'legacy/check-age] legacy/register-all [ann dee])  ;; only check-age is recorded
    (spouts/spill))                                 ;; print the bucket; return its value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :--> legacy.signup/check-age
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- legacy.signup/check-age
;;   ... INFO    :creating account for Ann
;;   ... INFO    :email ok for Dee
;;   ... INFO    :--> legacy.signup/check-age
;;   ... INFO    :    args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :    age ok for Dee
;;   ... INFO    :    returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :<-- legacy.signup/check-age
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

## See also

[`trace!`](trace-vars.md) · [`fill`](fill.md) · [index](README.md)
