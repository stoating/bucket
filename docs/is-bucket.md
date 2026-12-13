# `bucket?`

`bucket?` tells a bucket apart from any other value. It is useful while a
codebase is half migrated, when some functions return buckets and some
don't.

## What this page calls

- `legacy/parse-line`: existing code. It returns a plain map.
- `shop/parse-line`: the same step written for bucket. It returns a bucket.
- `b/bucket?`: the function this page is about.
- `b/grab`: puts a value in a bucket (see [`grab`](grab.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `bucket?` works

```clojure no-run
(b/bucket? x)
```

A bucket is a plain map, so `bucket?` checks its shape: a map with an
`:id`, a `:logs` vector and an `:errors` vector. It doesn't look at the
value.

```clojure
(b/bucket? (b/grab 1))  ;; grab makes a bucket
;; => true

(b/bucket? {:sku "pear" :qty 2})  ;; a plain map isn't one
;; => false
```

## Before: the legacy code

```clojure
(legacy/parse-line "pear:2")
;; => {:sku "pear", :qty 2}

(b/bucket? (legacy/parse-line "pear:2"))  ;; the legacy result is a plain map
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

(-> (legacy/parse-line "pear:2")  ;; a plain map
    (as-bucket)                   ;; grabbed into a new bucket
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => {:sku "pear", :qty 2}
;; prints:
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2}

(-> (shop/parse-line "pear:2")    ;; a bucket, with a log line
    (as-bucket)                   ;; used as it is
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => {:sku "pear", :qty 2}
;; prints:
;;   ... INFO    :parsed pear:2
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2}
```

The new step's bucket keeps its log line; the legacy result starts a bucket
of its own.

## In code written for bucket

Inside a chain you rarely need `bucket?`: [`pass`](pass.md) already checks
that a step returned a bucket, and records an error when it didn't:

```clojure
(-> (b/grab {:sku "pear" :qty 2 :total 1.5})  ;; a new bucket holding a priced line
    (b/pass shop/add-shipping)                ;; run add-shipping on the contents: it returns a map, not a bucket to pour in, so an error
    (spouts/spill :out :stdout))              ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (misuse): pass: the step must return a bucket (use grab), but it returned clojure.lang.PersistentArrayMap
;;   === Bucket Value ===
;;   nil
```

`shop/add-shipping` is a plain function, so it belongs in
[`stir-in`](stir-in.md), not `pass`.

## See also

[`failed?`](failed.md) · [index](README.md)
