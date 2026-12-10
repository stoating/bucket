# `pass`

Run a step on the bucket's value. A step takes a plain value and returns a
bucket; its value and errors replace the bucket's, its logs are appended. A
failed bucket skips the step and logs the skip.

```clojure no-run
(b/pass bucket step)
(b/pass bucket step :meta :merge :on-failure :skip :log-skip? true)
```

## Basic usage

```clojure
(-> (b/grab "apple:4")
    (b/pass shop/parse-line)
    (b/pass shop/price)
    (select-keys [:value :logs])
    (update :logs (partial map :value)))
;; => {:value {:sku "apple", :qty 4, :total 2.0}, :logs ("parsed apple:4" "priced 4 x apple")}
```

Once a step fails, the following steps are skipped, and each skip is logged
as a warning that names the step:

```clojure
(->> (-> (b/grab "kiwi:2")
         (b/pass shop/parse-line)
         (b/pass shop/price)
         (b/pass shop/price))
     :logs
     (map :value))
;; => ("parsed kiwi:2" "skipped pass shop/price: the bucket has 1 error")
```

A step that throws, or returns something other than a bucket, fails the
bucket instead of escaping:

```clojure
(map :message (:errors (b/pass (b/grab 4) (fn [qty] (/ 10 (- qty 4))))))
;; => ("Divide by zero")

(map :message (:errors (b/pass (b/grab {:total 2.0}) shop/add-shipping)))
;; => ("pass: the step must return a bucket (use grab), but it returned clojure.lang.PersistentArrayMap")
```

## Starting from legacy code

A legacy function returns a plain value, so it isn't a step on its own. Make
it one with [`wrap`](wrap.md) (traced, logged) or [`bucketize`](bucketize.md)
(just safe); either way its exceptions become errors:

```clojure
(-> (b/grab "apple:4")
    (b/pass (wrap legacy/parse-line))
    spouts/drain-value)
;; => {:sku "apple", :qty 4}

(->> (-> (b/grab "apple:four")
         (b/pass (b/bucketize legacy/parse-line)))
     spouts/drain-errors
     (map :message))
;; => ("bad quantity in \"apple:four\"")
```

To keep the legacy call exactly as it is and still see inside it, pass it
through [`fill`](fill.md): `(b/pass bucket (partial b/fill legacy/order-total))`.

## In a bucket-friendly codebase

Steps written for bucket chain directly. `:on-failure` lets a step run even
after a failure, e.g. to record an audit line:

```clojure
(defn audit [item]
  (b/grab item :logs (log/log [] "audited")))

(->> (-> (b/grab "kiwi:2")
         (b/pass shop/checkout)
         (b/pass audit :on-failure :continue))
     :logs
     (map :value))
;; => ("parsed kiwi:2" "audited")
```

`:meta` says how the step's meta combines with the bucket's (default
`:merge`, the step's keys win):

```clojure
(-> (b/grab 1 :meta {:request-id "r-1" :stage :start})
    (b/pass (fn [x] (b/grab (inc x) :meta {:stage :priced})))
    :meta)
;; => {:request-id "r-1", :stage :priced}
```

## With other bucket functions

`pass` and [`stir-in`](stir-in.md) mix in one chain: `pass` for steps,
`stir-in` for plain functions. [`recover`](recover.md) handles what failed:

```clojure
(-> (b/grab "kiwi:2")
    (b/pass shop/checkout)
    (b/stir-in shop/add-shipping)
    (b/recover (fn [_errors] (b/grab {:status :needs-review})))
    spouts/drain-value)
;; => {:status :needs-review}
```

A [`brigade`](brigade.md) is a step too, so it can be passed; so can a
[`gather-with`](gather-with.md) over the value:

```clojure
(->> (-> (b/grab ["apple:4" "pear:2"])
         (b/pass (partial b/gather-with shop/checkout)))
     spouts/drain-value
     (map :total))
;; => (2.0 1.5)
```

## See also

[`stir-in`](stir-in.md) · [`brigade`](brigade.md) · [`recover`](recover.md) ·
[index](README.md)
