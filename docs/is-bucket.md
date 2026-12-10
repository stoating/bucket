# `bucket?`

True for a bucket: a map with `:id`, `:value`, `:logs` and `:errors`.

```clojure no-run
(b/bucket? x)
```

## Basic usage

```clojure
(b/bucket? (b/grab 1))
;; => true

(b/bucket? {:value 1})
;; => false

(b/bucket? nil)
;; => false
```

## Starting from legacy code

During a migration, some functions already return buckets and some don't.
`bucket?` lets one call site accept both:

```clojure
(defn as-bucket [result]
  (if (b/bucket? result) result (b/grab result)))

(map (comp spouts/drain-value as-bucket)
     [(legacy/parse-line "pear:2") (shop/parse-line "pear:2")])
;; => ({:sku "pear", :qty 2} {:sku "pear", :qty 2})
```

## In a bucket-friendly codebase

Assert at a boundary that a function kept the step contract:

```clojure
(defn step? [f sample]
  (b/bucket? (f sample)))

[(step? shop/price {:sku "pear" :qty 2}) (step? shop/add-shipping {:total 1})]
;; => [true false]
```

## With other bucket functions

[`pass`](pass.md) already checks that a step returned a bucket and records
an error if not, so you rarely need `bucket?` inside a chain. With
`:grab-args :always`, [`bucketize`](bucketize.md) hands buckets to the
function as plain values, where `bucket?` can see them:

```clojure
(spouts/drain-value ((b/bucketize b/bucket? :grab-args :always) (b/grab 1)))
;; => true
```

## See also

[`failed?`](failed.md) · [index](README.md)
