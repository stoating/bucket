# `bucket?`

`bucket?` tells a bucket apart from any other value. It is useful while a
codebase is half migrated, when some functions return buckets and some
don't.

## What this page calls

- `legacy/check-email`: existing code. It returns the user, a plain map.
- `signup/check-email`: the same check written for bucket. It returns a
  bucket.
- `b/bucket?`: the function this page is about.
- `b/grab`: puts a value in a bucket (see [`grab`](grab.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/bucket? x)   ; => true for a bucket: a map with :id, :logs and :errors
```

No options.

## How `bucket?` works

A bucket is a plain map, so `bucket?` checks its shape: a map with an
`:id`, a `:logs` vector and an `:errors` vector. It doesn't look at the
value.

```clojure
(b/bucket? (b/grab 1))  ;; grab makes a bucket
;; => true

(b/bucket? ann)  ;; a plain map isn't one
;; => false
```

## Before: the legacy code

```clojure
(legacy/check-email ann)
;; => {:name "Ann", :email "ann@example.com", :age 34}

(b/bucket? (legacy/check-email ann))  ;; the legacy result is a plain map
;; => false
```

## After: with `bucket?`

During a migration, one call site can accept both kinds of result: buckets
pass through and plain values are grabbed. The rest of the code then only
deals with buckets:

```clojure
(defn as-bucket [result]
  (if (b/bucket? result)  ;; already a bucket?
    result                ;; yes: use it as it is
    (b/grab result)))     ;; no: a new bucket holding it

(-> (legacy/check-email ann)      ;; a plain map
    (as-bucket)                   ;; grabbed into a new bucket
    (spouts/spill))  ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   email ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}

(-> (signup/check-email ann)      ;; a bucket, with a log line
    (as-bucket)                   ;; used as it is
    (spouts/spill))  ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :email ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
```

The new step's bucket keeps its log line; the legacy result starts a bucket
of its own.

## In code written for bucket

Inside a chain you rarely need `bucket?`: [`pass`](pass.md) already checks
that a step returned a bucket, and records an error when it didn't:

```clojure
(-> (b/grab ann)                  ;; a new bucket holding Ann
    (b/pass signup/greeting)      ;; run greeting on the contents: it returns a string, not a bucket to pour in, so an error
    (spouts/spill))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (misuse): pass: signup/greeting returned java.lang.String, not a bucket. A step must return a bucket: make a plain function a step with b/step or b/wrap
;;   === Bucket Value ===
;;   nil
```

`signup/greeting` is a plain function, so it belongs in
[`stir-in`](stir-in.md), not `pass`.

## See also

[`failed?`](failed.md) · [index](README.md)
