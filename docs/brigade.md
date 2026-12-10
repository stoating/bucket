# `brigade`

Line steps up into one step, like a bucket brigade passing a bucket hand to
hand. Nothing runs until the brigade is called with a value.

```clojure no-run
(b/brigade step-1 step-2 ...)   ; => a step: value -> bucket
```

`((b/brigade f g h) x)` is `(-> (f x) (b/pass g) (b/pass h))`.

## Basic usage

```clojure
(def checkout (b/brigade shop/parse-line shop/price))

(spouts/drain-value (checkout "plum:3"))
;; => {:sku "plum", :qty 3, :total 3.75}

;; once a step fails, the rest are skipped and the skip is logged
(map :value (:logs (checkout "plum:three")))
;; => ("skipped pass shop/price: the bucket has 1 error")
```

A step that isn't a function is caught when the brigade is built, not when it
runs:

```clojure
(try (b/brigade shop/parse-line "price")
     (catch Exception e (ex-message e)))
;; => "brigade: step 2 is not a function (java.lang.String); a step takes a value and returns a bucket"
```

## Starting from legacy code

Legacy functions become steps with [`wrap`](wrap.md), and a brigade can mix
them with steps written for bucket. Each wrapped call is traced in the logs:

```clojure
(def price-legacy-line
  (b/brigade (wrap legacy/parse-line)
             (wrap legacy/line-total)))

(spouts/drain-value (price-legacy-line "pear:2"))
;; => 1.5

(->> (price-legacy-line "pear:2")
     :logs
     (map :value)
     (filter (fn [line] (str/starts-with? line "-->"))))
;; => ("--> legacy.shop/parse-line" "--> legacy.shop/line-total")
```

## In a bucket-friendly codebase

Name the business process once and use it everywhere: called directly,
passed, gathered over, or nested in a bigger brigade.

```clojure
(defn ship [item]
  (b/grab (assoc item :shipped true) :logs (log/log [] "shipped")))

(def fulfil (b/brigade shop/checkout ship))   ; brigades nest

(spouts/drain-value (fulfil "apple:4"))
;; => {:sku "apple", :qty 4, :total 2.0, :shipped true}
```

## With other bucket functions

A brigade is a step, so it works with [`pass`](pass.md) and
[`gather-with`](gather-with.md) like any other:

```clojure
(-> (b/grab "pear:2")
    (b/pass fulfil)
    spouts/drain-value
    :shipped)
;; => true

(->> ["apple:4" "pear:2"]
     (b/gather-with fulfil)
     spouts/drain-value
     (map :total))
;; => (2.0 1.5)
```

## See also

[`pass`](pass.md) · [`gather-with`](gather-with.md) · [index](README.md)
