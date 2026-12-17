# `trace!`, `untrace!`

`trace!` prepares functions so that [`fill`](fill.md) can record their
calls. Traced functions keep their contract exactly: same arguments,
same return values, same exceptions. Outside `fill`, nothing is recorded.
`untrace!` puts the originals back.

[`trace`](trace.md) traces a step you hand on, as a new function;
`trace!` (with the `!`, as it changes vars in place) traces functions
where they are, for every caller, inside `fill`.

## What this page calls

- `legacy/register`: existing code. It calls `check-email`, `check-age`
  and `create-account`, which prints the account it creates.
- `b/trace!`, `b/untrace!`: the functions this page is about.
- `b/fill`: calls a function and records the traced calls it makes (see
  [`fill`](fill.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/trace! & targets)     ; trace vars and namespaces; => the vars newly traced
(b/untrace! & targets)   ; undo it for these targets; => the vars restored
(b/untrace!)             ; undo it for every traced var
```

No options. Each target is a var (`#'my.ns/f`) or a namespace (a symbol
such as `'my.ns`, meaning all its functions). Naming something that can't
be traced (a macro, a multimethod, a protocol method, a value, bucket's
own namespaces or `clojure.*`) throws; inside a namespace it's skipped.

## How `trace!` works

1. **Find the vars**: a namespace means all its plain functions; macros,
   multimethods and protocol methods are skipped. Bucket's own namespaces
   and `clojure.*` can't be traced (named directly, they throw).
2. **Replace each var's function** with one that checks: is a `fill`
   running? If not, it calls the original. If so, it records the call
   around the original. The original is remembered for `untrace!`.
3. **Return the vars** newly traced.

Tracing is global, like any var change: every thread sees it. Only
calls through the var are seen, not inlined functions or code compiled
with direct linking. For tracing that undoes itself, use
[`with-tracing`](with-tracing.md).

## Before: the legacy code

Without tracing, `fill` sees only the value and the printed output:

```clojure
(-> (b/fill legacy/register dee)  ;; call register: a new bucket with the traced calls it made
    (spouts/spill))  ;; print the bucket; return its value
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   ... INFO    :email ok for Dee
;;   ... INFO    :age ok for Dee
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}
```

## After: with `trace!`

Trace the namespace once, at startup or in the REPL. Calls outside `fill`
behave exactly as before:

```clojure
(map str (b/trace! 'legacy.signup))  ;; trace the namespace; the vars it traced
;; => ("#'legacy.signup/check-email"
;;     "#'legacy.signup/register-all"
;;     "#'legacy.signup/create-account"
;;     "#'legacy.signup/register"
;;     "#'legacy.signup/check-age")

(legacy/register dee)
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   email ok for Dee
;;   age ok for Dee
;;   creating account for Dee
```

Inside `fill`, every call between them is recorded:

```clojure
(-> (b/fill legacy/register dee)  ;; call register: a new bucket with the traced calls it made
    (spouts/spill))  ;; print the bucket; return its value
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

Trace just the functions you care about to keep the trace short:

```clojure
(b/untrace!)                   ;; undo everything
(b/trace! #'legacy/check-age)  ;; trace one function

(-> (b/fill legacy/register dee)  ;; call register: a new bucket with the traced calls it made
    (spouts/spill))  ;; print the bucket; return its value
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   ... INFO    :email ok for Dee
;;   ... INFO    :--> legacy.signup/check-age
;;   ... INFO    :    args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :    age ok for Dee
;;   ... INFO    :    returning: {:name "Dee", :email "dee@example.com", :age 52}
;;   ... INFO    :<-- legacy.signup/check-age
;;   ... INFO    :creating account for Dee
;;   === Bucket Value ===
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}

(map str (b/untrace!))  ;; undo everything; the vars it restored
;; => ("#'legacy.signup/check-age")
```

## See also

[`fill`](fill.md) · [`with-tracing`](with-tracing.md) · [`wrap`](wrap.md) ·
[index](README.md)
