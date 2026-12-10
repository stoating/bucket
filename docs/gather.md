# `gather`

Combine buckets into one whose value is the vector of their values. Every
input is looked at: the result carries all their errors (so it fails if any
input failed), all their logs, and their merged meta. Entries that came from
an input record its id under `:bucket`.

```clojure no-run
(b/gather buckets)
(b/gather buckets :logs :concat :meta :merge :errors :collect)
```

## Basic usage

```clojure
(spouts/drain-value (b/gather [(b/grab 1) (b/grab 2) (b/grab 3)]))
;; => [1 2 3]

(-> (b/gather [(b/grab 1 :meta {:region "eu"}) (b/grab 2 :meta {:currency "EUR"})])
    :meta)
;; => {:region "eu", :currency "EUR"}

;; every error, not just the first, each tagged with its input
(let [ok (b/grab 1)
      out-of-stock (b/grab nil :errors ["out of stock"])
      no-price (b/grab nil :errors ["no price"])
      gathered (b/gather [ok out-of-stock no-price])]
  (map (juxt :message (fn [error] (= (:bucket error) (:id out-of-stock))))
       (:errors gathered)))
;; => (["out of stock" true] ["no price" false])
```

## Starting from legacy code

Run legacy calls independently, each in its own bucket via
[`wrap`](wrap.md), then gather: one bad input no longer hides the others.

```clojure
(let [lines ["apple:4" "kiwi:2" "pear:two"]
      gathered (b/gather (map (wrap legacy/order-total) (map vector lines)))]
  (map :message (:errors gathered)))
;; => ("no price for kiwi" "bad quantity in \"pear:two\"")
```

Compare with calling the legacy code on the whole order, which stops at the
first problem:

```clojure
(try (legacy/order-total ["apple:4" "kiwi:2" "pear:two"])
     (catch Exception e (ex-message e)))
;; => "bad quantity in \"pear:two\""
```

## In a bucket-friendly codebase

Gather results that were computed separately, e.g. the parts of an order
page, and choose how their logs and meta combine:

```clojure
(let [items (b/gather-with shop/checkout ["apple:4" "pear:2"])
      customer (b/grab {:name "Ann"} :logs (log/log [] "loaded customer") :meta {:customer-id 7})
      page (b/gather [customer items] :logs :chronological)]
  [(first (spouts/drain-value page)) (:meta page) (count (:logs page))])
;; => [{:name "Ann"} {:customer-id 7} 5]
```

| Option | Choices |
|---|---|
| `:logs` | `:concat` (default), `:chronological`, `:take-first`, `:take-last`, `:drop`, `[:keep-if pred]`, a function |
| `:meta` | `:merge` (default), `:take-first`, `:take-last`, `[:take-if pred]`, a function |
| `:errors` | `:collect` (default), `:take-first`, a function |

## With other bucket functions

[`gather-with`](gather-with.md) is `map` then `gather`. After gathering,
[`stir-in`](stir-in.md) works on the whole vector, and
[`recover`](recover.md) can keep what succeeded:

```clojure
(let [buckets (map shop/checkout ["apple:4" "kiwi:2" "pear:2"])]
  (-> (b/gather buckets)
      (b/recover (fn [_errors]
                   (b/grab (->> buckets
                                (remove b/failed?)
                                (map spouts/drain-value)))))
      (b/stir-in (fn [items] (map :sku items)))
      spouts/drain-value))
;; => ("apple" "pear")
```

## See also

[`gather-with`](gather-with.md) · [`collect-errors`](collect-errors.md) ·
[`pour-in`](pour-in.md) · [index](README.md)
