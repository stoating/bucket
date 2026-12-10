# `bucketize`

Turn a plain function of any number of arguments into one that takes buckets
(or plain values, which are grabbed) and returns a bucket. The result
continues the first argument's bucket; a failed argument means the function
isn't called; an exception becomes an error.

```clojure no-run
(b/bucketize f)
(b/bucketize f :meta :merge :grab-args :auto :unmark-args :auto :fn-name "..." :log-skip? true)
```

`bucketize` is [`wrap`](wrap.md) without the tracing, argument logging and
stdout capture.

## Basic usage

```clojure
(def add (b/bucketize +))

(spouts/drain-value (add (b/grab 1) 2 (b/grab 3)))
;; => 6

;; a failed argument: + is not called, the errors carry over
(b/failed? (add (b/grab 1) (b/grab nil :errors ["missing"])))
;; => true

;; an exception becomes an error
(map :message (:errors ((b/bucketize /) 1 0)))
;; => ("Divide by zero")
```

## Starting from legacy code

`bucketize` makes a legacy function safe to call with buckets, without
changing it and without adding log lines:

```clojure
(def line-total (b/bucketize legacy/line-total))

(-> (b/grab {:sku "pear" :qty 2})
    line-total
    spouts/drain-value)
;; => 1.5
;; prints:
;;   pricing 2 x pear

(map :message (:errors (line-total {:sku "kiwi" :qty 2})))
;; => ("no price for kiwi")
```

Use [`wrap`](wrap.md) instead when you want the call and its arguments in the
logs, and its printed output captured.

## In a bucket-friendly codebase

Combine the values of several buckets with an ordinary function, keeping the
first bucket's identity and everyone's logs and errors:

```clojure
(def order-total (b/bucketize (fn [& items] (reduce + (map :total items)))))

(let [apples (shop/checkout "apple:4")
      pears (shop/checkout "pear:2")]
  (spouts/drain-value (order-total apples pears)))
;; => 3.5
```

`:grab-args :never` insists on buckets, to catch a plain value passed by
mistake:

```clojure
(try ((b/bucketize inc :grab-args :never) 1)
     (catch Exception e (ex-message e)))
;; => "bucketize: argument 1 is not a bucket (java.lang.Long); wrap plain values with (bucket/grab x)"
```

## With other bucket functions

A bucketized one-argument function is a step, so it can be passed, put in a
[`brigade`](brigade.md) or used with [`gather-with`](gather-with.md):

```clojure
(-> (b/grab "plum:3")
    (b/pass shop/checkout)
    (b/pass (b/bucketize shop/add-shipping))
    spouts/drain-value
    :total)
;; => 8.74
```

## See also

[`wrap`](wrap.md) · [`stir-in`](stir-in.md) · [index](README.md)
