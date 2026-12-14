# `with-funnels`

`with-funnels` funnels some functions for the length of one call, then
undoes it, even if the call throws. Use it to look inside code for one
investigation, or one test, and leave everything as it was.

## What this page calls

- `legacy/register`, `legacy/register-all`, `legacy/check-age`: existing
  code. `register` checks a user (with `check-age`, among others) and
  creates their account, printing as it goes; `register-all` does it for
  each user.
- `b/with-funnels`: the function this page is about.
- `b/fill`: calls a function and records the funneled calls it makes (see
  [`fill`](fill.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/with-funnels targets thunk)   ; => what thunk returns
```

`targets` is a vector of vars and namespaces, as for
[`funnel!`](funnel.md); `thunk` is a function of no arguments. No
options.

## How `with-funnels` works

1. **Funnel the targets** (vars or namespaces, as for
   [`funnel!`](funnel.md)), remembering which were newly funneled.
2. **Call the function** of no arguments.
3. **Unfunnel** what step 1 funneled, in a `finally`, so it happens even
   when the function throws. Targets that were already funneled stay
   funneled.
4. **Return** what the function returned.

## Before: the legacy code

```clojure
(legacy/register dee)
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   creating account for Dee
```

## After: with `with-funnels`

```clojure
(b/with-funnels ['legacy.signup]  ;; funnel legacy.signup while this runs
  (fn []
    (-> (b/fill legacy/register dee)    ;; call register: a new bucket with every funneled call
        (spouts/spill :out :stdout))))  ;; print the bucket; return its value
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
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
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}
```

Afterwards nothing is funneled, so a `fill` records only the value and the
printed output:

```clojure
(-> (b/fill legacy/register dee)  ;; nothing funneled now: only the value and output
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}
```

## In code written for bucket

In tests, scope the funneling to the test so it never leaks into other
tests:

```clojure
(defn traced [targets f & args]
  (b/with-funnels targets            ;; funnel the targets while this runs
    (fn [] (apply b/fill f args))))  ;; call f: a new bucket with every funneled call

(-> (traced [#'legacy/check-age] legacy/register-all [ann dee])  ;; only check-age is recorded
    (spouts/spill :out :stdout))                                 ;; print the bucket; return its value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :--> legacy.signup/check-age
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34}
;;   ... INFO    :<-- legacy.signup/check-age
;;   ... INFO    :creating account for Ann
;;   ... INFO    :--> legacy.signup/check-age
;;   ... INFO    :    args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :    returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :<-- legacy.signup/check-age
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;    {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

## See also

[`funnel!`](funnel.md) · [`fill`](fill.md) · [index](README.md)
