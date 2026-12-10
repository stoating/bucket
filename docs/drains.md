# `drain-value`, `drain-errors`, `drain-logs`, `drain-meta`, `drain-id`, `drain-name`, `drain-timestamp`

Take one part out of a bucket, without printing anything.

```clojure no-run
(spouts/drain-value bucket)      ; :value
(spouts/drain-errors bucket)     ; :errors, a vector of entry maps
(spouts/drain-logs bucket)       ; :logs, a vector of entry maps
(spouts/drain-meta bucket)       ; :meta
(spouts/drain-id bucket)         ; :id, a ULID string
(spouts/drain-name bucket)       ; :name, or nil
(spouts/drain-timestamp bucket)  ; creation time from the id, epoch millis
```

## Basic usage

```clojure
(let [bucket (b/grab {:sku "pear"} :name "order-7" :meta {:channel "web"})]
  [(spouts/drain-value bucket) (spouts/drain-name bucket) (spouts/drain-meta bucket)])
;; => [{:sku "pear"} "order-7" {:channel "web"}]

(map :message (spouts/drain-errors (shop/checkout "kiwi:2")))
;; => ("no price for kiwi")

(map :value (spouts/drain-logs (shop/checkout "pear:2")))
;; => ("parsed pear:2" "priced 2 x pear")

;; ids are ULIDs: sortable, and they carry the creation time
(let [bucket (b/grab 1)]
  [(count (spouts/drain-id bucket))
   (<= (- (System/currentTimeMillis) 60000) (spouts/drain-timestamp bucket))])
;; => [26 true]
```

## Starting from legacy code

At the boundary back into legacy code, drain the value and turn a failure
into whatever the old code expects, here an exception:

```clojure
(defn total-or-throw [lines]
  (let [bucket (b/gather-with shop/checkout lines)]
    (if (b/failed? bucket)
      (throw (ex-info "order failed" {:errors (map :message (spouts/drain-errors bucket))}))
      (reduce + (map :total (spouts/drain-value bucket))))))

(total-or-throw ["apple:4" "pear:2"])
;; => 3.5

(try (total-or-throw ["apple:4" "kiwi:2"])
     (catch Exception e (ex-data e)))
;; => {:errors ("no price for kiwi")}
```

## In a bucket-friendly codebase

Drains make tests and assertions short:

```clojure
(let [bucket (shop/checkout "plum:3")]
  (and (= 3.75 (:total (spouts/drain-value bucket)))
       (empty? (spouts/drain-errors bucket))
       (= 2 (count (spouts/drain-logs bucket)))))
;; => true
```

## With other bucket functions

A drain is a plain function, so it ends a `->` chain or maps over a batch:

```clojure
(->> ["apple:4" "kiwi:2" "pear:2"]
     (map shop/checkout)
     (remove b/failed?)
     (map spouts/drain-value)
     (map :sku))
;; => ("apple" "pear")
```

## See also

[`spill`](spill.md) prints as it drains ·
[`collect-errors`](collect-errors.md) · [index](README.md)
