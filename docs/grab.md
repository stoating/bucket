# `grab`

Put a value in a fresh bucket, optionally with logs, errors, meta and a name.

```clojure no-run
(b/grab)
(b/grab value)
(b/grab value :logs [...] :errors [...] :meta {...} :name "...")
```

The first argument is always the value; options follow it in pairs.

## Basic usage

```clojure
(:value (b/grab 42))
;; => 42

(-> (b/grab {:sku "apple" :qty 4} :name "order-7" :meta {:channel "web"})
    (select-keys [:value :name :meta]))
;; => {:value {:sku "apple", :qty 4}, :name "order-7", :meta {:channel "web"}}

;; a failed bucket: any error marks it failed; the value is usually nil
(b/failed? (b/grab nil :errors ["db down"]))
;; => true

;; a keyword value is still the value
(:value (b/grab :meta))
;; => :meta
```

Mistakes throw right away, with a hint:

```clojure
(try (b/grab "data" :nmae "x")
     (catch Exception e (ex-message e)))
;; => "grab: unknown option :nmae (:nmae -> did you mean :name?). Allowed: :errors, :logs, :meta, :name"
```

## Starting from legacy code

Legacy functions return plain values and throw. `grab` is the simplest way to
bring their results into a bucket, at the boundary where your new code starts:

```clojure
(def parsed (b/grab (legacy/parse-line "apple:4") :name "line-1"))

(:value parsed)
;; => {:sku "apple", :qty 4}
```

`grab` doesn't catch anything: if the legacy call throws, it throws before
`grab` runs. To turn a throw into an error, call the legacy function through
[`wrap`](wrap.md), [`bucketize`](bucketize.md) or [`fill`](fill.md) instead.

## In a bucket-friendly codebase

A step is a function from a plain value to a bucket, and `grab` is how a step
returns. Log what it did and record what went wrong:

```clojure
(defn reserve-stock [{:keys [sku qty] :as item}]
  (if (<= qty 10)
    (-> (b/grab (assoc item :reserved true))
        (log/info (str "reserved " qty " x " sku)))
    (b/grab nil :errors [(str "only 10 " sku " in stock")])))

(:value (reserve-stock {:sku "apple" :qty 4}))
;; => {:sku "apple", :qty 4, :reserved true}

(map :message (:errors (reserve-stock {:sku "apple" :qty 40})))
;; => ("only 10 apple in stock")
```

## With other bucket functions

`grab` starts a chain that [`pass`](pass.md) and [`stir-in`](stir-in.md)
continue, and its logs carry through:

```clojure
(-> (b/grab "apple:4" :name "order-7")
    (b/pass shop/checkout)
    (b/stir-in shop/add-shipping)
    spouts/drain-value)
;; => {:sku "apple", :qty 4, :total 6.99}
```

Gather several grabbed buckets into one with [`gather`](gather.md):

```clojure
(:value (b/gather [(b/grab 1) (b/grab 2) (b/grab 3)]))
;; => [1 2 3]
```

In [`recover`](recover.md), `grab` builds the replacement for a failure:

```clojure
(-> (b/grab nil :errors ["price service down"])
    (b/recover (fn [_errors] (b/grab {:total 0 :status :needs-review})))
    spouts/drain-value)
;; => {:total 0, :status :needs-review}
```

## See also

[`fail`](fail.md) adds errors to an existing bucket ·
[`bucketize`](bucketize.md) turns a function into one on buckets ·
[index](README.md)
