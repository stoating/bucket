# `failed?`

True when the bucket has errors. Any error marks a bucket failed, whatever
its value.

```clojure no-run
(b/failed? bucket)
```

## Basic usage

```clojure
(b/failed? (b/grab 1))
;; => false

(b/failed? (b/grab nil :errors ["no price for kiwi"]))
;; => true

;; an error with no details still counts
(b/failed? (b/grab 1 :errors [nil]))
;; => true
```

## Starting from legacy code

Legacy code answers "did it work?" with an exception. After
[`wrap`](wrap.md), `failed?` is the plain boolean version:

```clojure
(map (fn [line] (b/failed? (wrap legacy/parse-line line)))
     ["apple:4" "apple:four"])
;; => (false true)
```

## In a bucket-friendly codebase

Branch on the outcome at the edge of your program, e.g. to pick a response:

```clojure
(defn respond [bucket]
  (if (b/failed? bucket)
    {:status 422 :body (map :message (spouts/drain-errors bucket))}
    {:status 200 :body (spouts/drain-value bucket)}))

(respond (shop/checkout "kiwi:2"))
;; => {:status 422, :body ("no price for kiwi")}

(:status (respond (shop/checkout "pear:2")))
;; => 200
```

## With other bucket functions

Split a batch into what worked and what didn't, instead of
[`gather`](gather.md)ing everything into one failure:

```clojure
(let [results (map shop/checkout ["apple:4" "kiwi:2" "pear:2"])
      {good false bad true} (group-by b/failed? results)]
  [(map (comp :sku spouts/drain-value) good)
   (mapcat (comp (partial map :message) spouts/drain-errors) bad)])
;; => [("apple" "pear") ("no price for kiwi")]
```

## See also

[`bucket?`](is-bucket.md) · [`recover`](recover.md) · [index](README.md)
