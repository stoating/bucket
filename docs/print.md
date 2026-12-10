# `print`

Print the whole bucket (id, name, meta, value, logs, errors) with secrets
redacted, to stdout and/or an `.edn` file.

```clojure no-run
(b/print bucket)
(b/print bucket :out :both :dir "..." :name "..." :timestamp? true)
```

`:out` is `:both` (default), `:stdout`, `:file` or `:none`.

## Basic usage

```clojure
(b/print (b/grab {:sku "pear"} :name "order-7") :out :stdout)
;; prints:
;;   === Bucket ===
;;   :name "order-7"
;;   :value {:sku "pear"}

(b/print (b/grab 1 :name "order-7") :out :file :dir "out/docs" :timestamp? false)
;; prints:
;;   Bucket written to: out/docs/order-7-bucket.edn
```

## Starting from legacy code

When a wrapped legacy call misbehaves, print the whole bucket to see its
value, errors and trace at once:

```clojure
(b/print (wrap legacy/order-total ["apple:4" "kiwi:2"]) :out :stdout)
;; prints:
;;   :message "no price for kiwi"
;;   "--> legacy.shop/order-total"
```

## In a bucket-friendly codebase

Secrets stay hidden in the printout, whether marked values or flagged keys:

```clojure
(b/print (b/grab {:user "ann" :card (secret/mark "4242 4242 4242 4242")}) :out :stdout)
;; prints:
;;   :card <redacted>
```

## With other bucket functions

[`spill`](spill.md) prints the parts you choose and returns the value;
`print` shows everything and returns `nil`. `(spouts/spill b :bucket-out :stdout)`
includes the same printout among the others. For a quick look in the middle
of a chain, use `doto`:

```clojure
(-> (b/grab "pear:2")
    (b/pass shop/checkout)
    (doto (b/print :out :none))
    spouts/drain-value)
;; => {:sku "pear", :qty 2, :total 1.5}
```

## See also

[`spill`](spill.md) · [`serialize-bucket`](serialize-bucket.md) · [index](README.md)
