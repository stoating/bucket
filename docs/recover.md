# `recover`

Handle a failed bucket. `(f errors)` gets the errors and returns a bucket
that replaces the failure: a successful one clears the errors, a failed one
replaces them. The logs keep a record of what was recovered from. A bucket
without errors passes through untouched.

```clojure no-run
(b/recover bucket f)
(b/recover bucket f :meta :merge)
```

## Basic usage

```clojure
(-> (b/grab nil :errors ["price service down"])
    (b/recover (fn [_errors] (b/grab {:total 0 :status :needs-review})))
    spouts/drain-value)
;; => {:total 0, :status :needs-review}

(->> (-> (b/grab nil :errors ["price service down"])
         (b/recover (fn [_errors] (b/grab 0))))
     :logs
     (map :value))
;; => ("recovered from 1 error: price service down")

;; a successful bucket is left alone
(spouts/drain-value (b/recover (b/grab 5) (fn [_errors] (b/grab 0))))
;; => 5
```

## Starting from legacy code

Legacy code signals failure by throwing; once a call is wrapped, `recover`
is the `catch`. Look at the errors to decide:

```clojure
(defn price-or-zero [line]
  (-> (wrap legacy/order-total [line])
      (b/recover (fn [errors]
                   (if (some (fn [error] (str/starts-with? (:message error) "no price")) errors)
                     (b/grab 0)
                     (b/grab nil :errors errors))))))   ; anything else stays a failure

(spouts/drain-value (price-or-zero "kiwi:2"))
;; => 0

(b/failed? (price-or-zero "pear:two"))
;; => true
```

## In a bucket-friendly codebase

Fall back to a default, a cache or a second source, and keep going:

```clojure
(def cached-prices {"kiwi" 0.40})

(defn price-from-cache [item]
  (if-let [unit (cached-prices (:sku item))]
    (b/grab (assoc item :total (* unit (:qty item)) :cached true))
    (b/grab nil :errors [(str "no cached price for " (:sku item))])))

(-> (b/grab "kiwi:2")
    (b/pass shop/parse-line)
    (b/pass (fn [item]
              (b/recover (shop/price item)
                         (fn [_errors] (price-from-cache item)))))
    spouts/drain-value)
;; => {:sku "kiwi", :qty 2, :total 0.8, :cached true}
```

## With other bucket functions

`recover` sits anywhere in a chain; the steps after it run on the
replacement:

```clojure
(-> (b/grab "kiwi:2")
    (b/pass shop/checkout)
    (b/recover (fn [_errors] (b/grab {:sku "kiwi" :qty 2 :total 0})))
    (b/stir-in shop/add-shipping)
    spouts/drain-value
    :total)
;; => 4.99
```

## See also

[`fail`](fail.md) · [`failed?`](failed.md) · [index](README.md)
