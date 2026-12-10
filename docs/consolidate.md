# `consolidate`

Flatten a bucket whose value is a bucket. The inner bucket's value and errors
are taken and its logs appended.

```clojure no-run
(b/consolidate bucket)
(b/consolidate bucket :meta :merge)
```

## Basic usage

```clojure
(spouts/drain-value (b/consolidate (b/grab (b/grab 5))))
;; => 5

;; the inner bucket's logs and errors come along
(let [inner (b/grab nil :errors ["out of stock"])
      outer (b/grab inner :logs (log/log [] "checked stock"))]
  (-> (b/consolidate outer)
      (select-keys [:value])
      (assoc :failed? (b/failed? (b/consolidate outer)))))
;; => {:value nil, :failed? true}

;; a value that isn't a bucket is an error, not an exception
(map :message (:errors (b/consolidate (b/grab {:a 1}))))
;; => ("consolidate: the value must be a bucket, but it is clojure.lang.PersistentArrayMap")
```

## Starting from legacy code

Nested buckets turn up when a step is applied with [`stir-in`](stir-in.md)
instead of [`pass`](pass.md): `stir-in` wraps whatever the function returns,
bucket or not. `consolidate` fixes that up:

```clojure
(-> (b/grab "apple:4")
    (b/stir-in (wrap legacy/parse-line))   ; value is now a bucket
    b/consolidate
    spouts/drain-value)
;; => {:sku "apple", :qty 4}
```

## In a bucket-friendly codebase

A function that decides which step to run next can return the step's bucket
as a value; `consolidate` then flattens it into the chain:

```clojure
(defn route [item]
  (if (> (:total item) 3)
    (b/grab (assoc item :route :courier))
    (b/grab (assoc item :route :post))))

(-> (b/grab "plum:3")
    (b/pass shop/checkout)
    (b/stir-in route)
    b/consolidate
    spouts/drain-value
    :route)
;; => :courier
```

## With other bucket functions

`pass` is [`stir-in`](stir-in.md) followed by `consolidate`, so the two
chains below give the same value:

```clojure
(= (spouts/drain-value (b/pass (b/grab "pear:2") shop/checkout))
   (spouts/drain-value (b/consolidate (b/stir-in (b/grab "pear:2") shop/checkout))))
;; => true
```

## See also

[`pass`](pass.md) · [`stir-in`](stir-in.md) · [index](README.md)
