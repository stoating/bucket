# `funnel!`, `unfunnel!`

`funnel!` prepares functions so that [`fill`](fill.md) can record their
calls. Funneled functions keep their contract exactly: same arguments,
same return values, same exceptions. Outside `fill`, nothing is recorded.
`unfunnel!` puts the originals back.

## What this page calls

- `legacy/register`: existing code. It calls `check-email`, `check-age`
  and `create-account`, which prints the account it creates.
- `b/funnel!`, `b/unfunnel!`: the functions this page is about.
- `b/fill`: calls a function and records the funneled calls it makes (see
  [`fill`](fill.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/funnel! & targets)     ; funnel vars and namespaces; => the vars newly funneled
(b/unfunnel! & targets)   ; undo it for these targets; => the vars restored
(b/unfunnel!)             ; undo it for every funneled var
```

No options. Each target is a var (`#'my.ns/f`) or a namespace (a symbol
such as `'my.ns`, meaning all its functions). Naming something that can't
be funneled (a macro, a multimethod, a protocol method, a value, bucket's
own namespaces or `clojure.*`) throws; inside a namespace it's skipped.

## How `funnel!` works

1. **Find the vars**: a namespace means all its plain functions; macros,
   multimethods and protocol methods are skipped. Bucket's own namespaces
   and `clojure.*` can't be funneled (named directly, they throw).
2. **Replace each var's function** with one that checks: is a `fill`
   running? If not, it calls the original. If so, it records the call
   around the original. The original is remembered for `unfunnel!`.
3. **Return the vars** newly funneled.

Funneling is global, like any var change: every thread sees it. Only
calls through the var are seen, not inlined functions or code compiled
with direct linking. For a funnel that undoes itself, use
[`with-funnels`](with-funnels.md).

## Before: the legacy code

Without funneling, `fill` sees only the value and the printed output:

```clojure
(-> (b/fill legacy/register dee)  ;; call register: a new bucket with the funneled calls it made
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}
```

## After: with `funnel!`

Funnel the namespace once, at startup or in the REPL. Calls outside `fill`
behave exactly as before:

```clojure
(map str (b/funnel! 'legacy.signup))  ;; funnel the namespace; the vars it funneled
;; => ("#'legacy.signup/check-email"
;;     "#'legacy.signup/register-all"
;;     "#'legacy.signup/create-account"
;;     "#'legacy.signup/register"
;;     "#'legacy.signup/check-age")

(legacy/register dee)
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   creating account for Dee
```

Inside `fill`, every call between them is recorded:

```clojure
(-> (b/fill legacy/register dee)  ;; call register: a new bucket with the funneled calls it made
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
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

Funnel just the functions you care about to keep the trace short:

```clojure
(b/unfunnel!)                   ;; undo everything
(b/funnel! #'legacy/check-age)  ;; funnel one function

(-> (b/fill legacy/register dee)  ;; call register: a new bucket with the funneled calls it made
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   ... INFO    :--> legacy.signup/check-age
;;   ... INFO    :    args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :    returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :<-- legacy.signup/check-age
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}

(map str (b/unfunnel!))  ;; undo everything; the vars it restored
;; => ("#'legacy.signup/check-age")
```

## See also

[`fill`](fill.md) · [`with-funnels`](with-funnels.md) · [`wrap`](wrap.md) ·
[index](README.md)
