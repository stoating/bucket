# `pour-in`

Pour one bucket into another: the values combine, logs and errors are
collected, meta merges. The filled bucket (the first argument) keeps its id
and name, so in a `->` chain the threaded bucket is the one that continues.

```clojure no-run
(spouts/pour-in to-bucket from-bucket)
(spouts/pour-in to-bucket from-bucket :type :auto :logs :concat :errors :collect :meta :merge :name "...")
```

`:type` says how the values combine. `:auto` (default) picks by type: maps
merge, sequences concatenate, sets union, a function is applied to the other
value, `nil` gives the other value, anything else becomes `[from to]`. Or
`:stir-in`, `:gather`, `:drop`, or a function `(fn [from to] ...)`.

## Basic usage

```clojure
(let [order (b/grab {:sku "pear" :qty 2} :name "order-7")
      shipping (b/grab {:carrier "post" :days 2})]
  (-> order
      (spouts/pour-in shipping)
      (select-keys [:name :value])))
;; => {:name "order-7", :value {:carrier "post", :days 2, :sku "pear", :qty 2}}

;; sequences concatenate, from first
(spouts/drain-value (spouts/pour-in (b/grab [3 4]) (b/grab [1 2])))
;; => [1 2 3 4]

;; choose the combination
(spouts/drain-value (spouts/pour-in (b/grab 10) (b/grab 5) :type (fn [from to] (+ from to))))
;; => 15
```

If either bucket failed, the values aren't combined and all errors are kept:

```clojure
(let [result (spouts/pour-in (b/grab {:sku "pear"}) (b/grab nil :errors ["no shipping quote"]))]
  [(spouts/drain-value result) (map :message (spouts/drain-errors result))])
;; => [nil ("no shipping quote")]
```

## Starting from legacy code

Combine the results of two legacy calls, each made safe with
[`wrap`](wrap.md), into one bucket with both traces:

```clojure
(let [item (wrap legacy/parse-line "pear:2")
      unit (wrap (fn [line] {:unit (legacy/unit-price (:sku (legacy/parse-line line)))}) "pear:2")
      combined (spouts/pour-in item unit)]
  [(spouts/drain-value combined)
   (count (filter (fn [entry] (str/starts-with? (:value entry) "-->")) (spouts/drain-logs combined)))])
;; => [{:unit 0.75, :sku "pear", :qty 2} 2]
```

## In a bucket-friendly codebase

Enrich a record step by step from separate sources, keeping one identity:

```clojure
(defn shipping-quote [item]
  (b/grab {:shipping (if (> (:total item) 3) 0 4.99)}
          :logs (log/log [] "quoted shipping")))

(let [priced (shop/checkout "plum:3")]
  (-> priced
      (spouts/pour-in (b/pass priced shipping-quote))
      spouts/drain-value))
;; => {:sku "plum", :qty 3, :total 3.75, :shipping 0}
```

`:meta :snapshot` keeps a history of the buckets poured in under
`:previous-buckets`.

## With other bucket functions

[`gather`](gather.md) combines many buckets into a new one with a vector
value; `pour-in` fills an existing bucket from another, keeping its
identity. With `:type :gather`, `pour-in` gives the pair instead of merging:

```clojure
(spouts/drain-value (spouts/pour-in (b/grab {:a 1}) (b/grab {:b 2}) :type :gather))
;; => [{:b 2} {:a 1}]
```

## See also

[`gather`](gather.md) · [index](README.md)
