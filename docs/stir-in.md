# `stir-in`

Apply a plain function to the bucket's value. The function knows nothing
about buckets; an exception it throws becomes an error. A failed bucket skips
it and logs the skip.

```clojure no-run
(b/stir-in bucket f)
```

## Basic usage

```clojure
(-> (b/grab "  Apple ")
    (b/stir-in str/trim)
    (b/stir-in str/lower-case)
    spouts/drain-value)
;; => "apple"

;; an exception becomes an error, and later steps are skipped
(-> (b/grab "four")
    (b/stir-in parse-long)
    (b/stir-in inc)
    b/failed?)
;; => true
```

## Starting from legacy code

`stir-in` is the lightest way to run a legacy function on a bucket's value:
no wrapper, just a safety net. What it prints still goes to stdout (use
[`wrap`](wrap.md) to capture it into the logs):

```clojure
(-> (b/grab "apple:4")
    (b/stir-in legacy/parse-line)
    (b/stir-in legacy/line-total)
    spouts/drain-value)
;; => 2.0
;; prints:
;;   pricing 4 x apple

(->> (-> (b/grab "kiwi:2")
         (b/stir-in legacy/parse-line)
         (b/stir-in legacy/line-total))
     spouts/drain-errors
     (map :message))
;; => ("no price for kiwi")
```

## In a bucket-friendly codebase

Not every function needs to return a bucket. Keep small transformations
plain and `stir-in` them between steps:

```clojure
(-> (b/grab "pear:2")
    (b/pass shop/checkout)
    (b/stir-in shop/add-shipping)
    (b/stir-in (fn [item] (update item :total (fn [total] (/ (Math/round (* total 100)) 100.0)))))
    spouts/drain-value)
;; => {:sku "pear", :qty 2, :total 6.49}
```

## With other bucket functions

`(stir-in b f)` is `(pass b (fn [x] (grab (f x))))`, minus the extra code.
After a [`gather`](gather.md), the value is a vector, so plain sequence
functions apply:

```clojure
(-> (b/gather-with shop/checkout ["apple:4" "pear:2" "plum:3"])
    (b/stir-in (fn [items] (reduce + (map :total items))))
    spouts/drain-value)
;; => 7.25
```

## See also

[`pass`](pass.md) · [`bucketize`](bucketize.md) · [index](README.md)
