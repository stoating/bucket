# `serialize-bucket`

Turn a bucket into EDN or JSON text, with secrets redacted, print it and/or
write it to a file, and return the text.

```clojure no-run
(reserve/serialize-bucket bucket)
(reserve/serialize-bucket bucket :format :json :out :file :dir "..." :name "..." :timestamp? true)
```

`:format` is `:edn` (default) or `:json`; `:out` is `:both` (default),
`:stdout`, `:file` or `:none`.

## Basic usage

```clojure
(-> (b/grab {:sku "pear" :qty 2} :name "order-7")
    (reserve/serialize-bucket :out :none)
    clojure.edn/read-string
    (select-keys [:name :value]))
;; => {:name "order-7", :value {:sku "pear", :qty 2}}

(-> (b/grab {:sku "pear"})
    (reserve/serialize-bucket :format :json :out :none)
    (str/includes? "\"sku\":\"pear\""))
;; => true
```

## Starting from legacy code

Keep a record of a failing legacy call to look at later or attach to a
ticket: the exception is serialized with its message and class:

```clojure
(-> (wrap legacy/parse-line "pear:two")
    (reserve/serialize-bucket :format :json :out :none)
    (str/includes? "bad quantity"))
;; => true
```

## In a bucket-friendly codebase

Send a bucket to another service or a log store. Secrets never make it into
the text:

```clojure
(-> (b/grab {:user "ann" :card (secret/mark "4242 4242 4242 4242")})
    (reserve/serialize-bucket :out :none)
    (str/includes? "4242"))
;; => false

(reserve/serialize-bucket (b/grab 1 :name "job") :out :file :dir "out/docs" :name "job" :timestamp? false)
;; prints:
;;   Bucket serialized to: out/docs/job.edn
```

## With other bucket functions

Serialize the outcome of a whole batch from [`gather-with`](gather-with.md):

```clojure
(->> (-> (b/gather-with shop/checkout ["apple:4" "kiwi:2"])
         (reserve/serialize-bucket :out :none))
     clojure.edn/read-string
     :errors
     (map :message))
;; => ("no price for kiwi")
```

## See also

[`print`](print.md) · [`spill`](spill.md) · [`summarize`](summarize.md) ·
[index](README.md)
