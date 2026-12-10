# `fail`

Return a bucket failed with the given errors added, and its value set to
`nil`. Each error may be an exception, a message, a map, or `nil`.

```clojure no-run
(b/fail bucket error ...)
```

## Basic usage

```clojure
(let [failed (b/fail (b/grab 42) "stock check failed")]
  [(b/failed? failed) (spouts/drain-value failed) (map :message (:errors failed))])
;; => [true nil ("stock check failed")]

;; errors are added, the existing ones kept
(->> (-> (b/grab nil :errors ["first"])
         (b/fail (ex-info "second" {:code 2})))
     :errors
     (map :message))
;; => ("first" "second")
```

`fail` keeps the bucket's id, name, logs and meta; [`grab`](grab.md) with
`:errors` makes a new bucket instead.

## Starting from legacy code

Legacy code often reports problems in its return value rather than by
throwing. `fail` turns such a value into a real failure:

```clojure
(defn check-stock [{:keys [sku qty] :as item}]
  (let [bucket (b/grab item :name (str "stock-" sku))]
    (if (> qty 10)
      (b/fail bucket {:message "not enough stock" :sku sku :wanted qty})
      bucket)))

(-> (check-stock {:sku "plum" :qty 12})
    spouts/drain-errors
    first
    (select-keys [:message :sku]))
;; => {:message "not enough stock", :sku "plum"}
```

## In a bucket-friendly codebase

Inside a step, `fail` reads well when you already hold the bucket you are
building:

```clojure
(defn limit-order [item]
  (cond-> (b/grab item)
    (> (:total item) 3) (b/fail "orders over 3.00 need approval")))

(->> (-> (b/grab "plum:3")
         (b/pass shop/checkout)
         (b/pass limit-order))
     spouts/drain-errors
     (map :message))
;; => ("orders over 3.00 need approval")
```

## With other bucket functions

A failed bucket makes [`pass`](pass.md) and [`stir-in`](stir-in.md) skip,
until [`recover`](recover.md) replaces the failure:

```clojure
(-> (b/grab {:total 3.75})
    (b/fail "needs approval")
    (b/stir-in shop/add-shipping)                     ; skipped
    (b/recover (fn [_errors] (b/grab {:total 0 :held true})))
    spouts/drain-value)
;; => {:total 0, :held true}
```

## See also

[`grab`](grab.md) · [`failed?`](failed.md) · [`recover`](recover.md) ·
[index](README.md)
