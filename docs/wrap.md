# `wrap`

Call an ordinary function and get a bucket back. The call is traced
(`-->` / `<--`), its arguments and result logged, what it prints captured
into the logs, and an exception turned into an error. Arguments may be plain
values or buckets. Values marked secret reach the function as they are but
are logged as `<redacted>`.

```clojure no-run
(wrap f a b ...)          ; call now
(wrap opts f a b ...)     ; call now, with options
(wrap f)                  ; a function of buckets/values returning a bucket
(wrap opts f)
```

Common options: `:log-args?`, `:log-return?`, `:log-function?`,
`:redirect-stdout?` (all default `true`), `:secret-keys`, `:log-limits`,
`:fn-name`, `:grab-args`. See the docstring for the full list.

## Basic usage

```clojure
(spouts/drain-value (wrap / 10 4))
;; => 5/2

(map :message (spouts/drain-errors (wrap / 1 0)))
;; => ("Divide by zero")

(map :value (spouts/drain-logs (wrap + 1 2)))
;; => ("--> clojure.core/+" "args: [1 2]" "returning: 3" "<-- clojure.core/+")

;; quieter
(map :value (spouts/drain-logs (wrap {:log-args? false :log-return? false} + 1 2)))
;; => ("--> clojure.core/+" "<-- clojure.core/+")
```

## Starting from legacy code

This is what `wrap` is for: call existing code, unchanged, and get a full
record of the call. Printed output lands in the logs instead of stdout:

```clojure
(->> (wrap legacy/order-total ["apple:4" "pear:2"])
     spouts/drain-logs
     (map :value))
;; => ("--> legacy.shop/order-total" "args: [[\"apple:4\" \"pear:2\"]]" "pricing 4 x apple" "pricing 2 x pear" "returning: 3.5" "<-- legacy.shop/order-total")
```

Keep secrets out of the record. Marked values and flagged keys are logged as
`<redacted>`:

```clojure
(defn charge [card amount]
  {:charged amount :last4 (subs card 15)})

(->> (wrap charge (secret/mark "4242 4242 4242 4242") 2.0)
     spouts/drain-logs
     (map :value)
     second)
;; => "args: [<redacted> 2.0]"

(->> (wrap {:secret-keys #{:card}} identity {:user "ann" :card "4242 4242 4242 4242"})
     spouts/drain-logs
     (map :value)
     second)
;; => "args: [{:user \"ann\", :card <redacted>}]"
```

`(wrap f)` makes a reusable, safe version of a legacy function:

```clojure
(def parse-line (wrap legacy/parse-line))

(map b/failed? [(parse-line "pear:2") (parse-line "pear:two")])
;; => (false true)
```

## In a bucket-friendly codebase

A wrapped function is a step, so library calls slot into a chain of steps
written for bucket, with their trace nested in the chain's logs:

```clojure
(->> (-> (b/grab "pear:2")
         (b/pass shop/checkout)
         (b/pass (wrap shop/add-shipping)))
     spouts/drain-logs
     (map :value))
;; => ("parsed pear:2" "priced 2 x pear" "--> shop/add-shipping" "args: [{:sku \"pear\", :qty 2, :total 1.5}]" "returning: {:sku \"pear\", :qty 2, :total 6.49}" "<-- shop/add-shipping")
```

If `f` returns a bucket, it is used as is (logs appended), so wrapping a
bucket-friendly step only adds the trace:

```clojure
(spouts/drain-value (wrap shop/checkout "pear:2"))
;; => {:sku "pear", :qty 2, :total 1.5}
```

## With other bucket functions

Wrapped calls gather like any other step ([`gather-with`](gather-with.md)),
and buckets passed as arguments bring their history along:

```clojure
(let [item (shop/checkout "plum:3")
      with-shipping (wrap shop/add-shipping item)]
  [(:total (spouts/drain-value with-shipping))
   (= (spouts/drain-id item) (spouts/drain-id with-shipping))
   (count (spouts/drain-logs with-shipping))])
;; => [8.74 true 6]
```

## See also

[`bucketize`](bucketize.md) (the same without tracing) · [`fill`](fill.md)
(trace without changing the code) · [index](README.md)
