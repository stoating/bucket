# `spill`

The end of a chain: print or save what happened, then return the value. By
default the logs, errors and value go to stdout and to files; meta, id, name
and the whole bucket are off until you ask for them.

```clojure no-run
(spouts/spill bucket)
(spouts/spill bucket :out :stdout)
(spouts/spill bucket :out :file :error-out :both :dir "out/run" :name "nightly")
```

| Option | Default | Choices / meaning |
|---|---|---|
| `:out` | `:both` | where value, logs and errors go: `:none` `:stdout` `:file` `:both` |
| `:value-out` `:log-out` `:error-out` | `:out` | override `:out` for one part |
| `:meta-out` `:id-out` `:name-out` `:bucket-out` | `:none` | turn on the other parts |
| `:exit` | `:continue` | on errors: `:continue`, or `:success` / `:fail` to end the process |
| `:dir` | per part | directory for every file |
| `:name` | bucket name, else id | base file name |
| `:timestamp?` | `true` | prefix file names with a timestamp |
| `:require-value` | `false` | throw when the value is `nil` |

## Basic usage

```clojure
(spouts/spill (shop/checkout "pear:2") :out :stdout)
;; => {:sku "pear", :qty 2, :total 1.5}
;; prints:
;;   ... INFO    :parsed pear:2
;;   ... INFO    :priced 2 x pear
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2, :total 1.5}

;; nothing printed, just the value
(spouts/spill (shop/checkout "pear:2") :out :none)
;; => {:sku "pear", :qty 2, :total 1.5}

;; a failed bucket: errors are reported, the value is nil
(spouts/spill (shop/checkout "kiwi:2") :out :stdout :value-out :none)
;; => nil
;; prints:
;;   error 1/1: no price for kiwi
```

Ask for the other parts by name:

```clojure
(spouts/spill (b/grab 1 :name "order-7" :meta {:channel "web"})
              :out :none :name-out :stdout :meta-out :stdout)
;; prints:
;;   order-7
;;   :channel "web"
```

## Starting from legacy code

Spill the result of a wrapped legacy call to see its trace, its printed
output and its exception, without a debugger:

```clojure
(spouts/spill (wrap legacy/order-total ["apple:4" "kiwi:2"]) :out :stdout)
;; => nil
;; prints:
;;   --> legacy.shop/order-total
;;   pricing 4 x apple
;;   error 1/1: ExceptionInfo: no price for kiwi
```

## In a bucket-friendly codebase

In a script, spill once at the end: logs and errors go to the console and to
files, and `:exit :fail` turns a failure into a non-zero exit status for
cron or CI (left out here, so the docs keep running):

```clojure
(spouts/spill (b/gather-with shop/checkout ["apple:4" "pear:2"])
              :out :file :dir "out/docs" :name "nightly" :timestamp? false)
;; prints:
;;   Value written to: out/docs/nightly-value.edn

(->> (.listFiles (java.io.File. "out/docs"))
     (map (fn [file] (.getName file)))
     (filter (fn [file-name] (str/starts-with? file-name "nightly")))
     sort)
;; => ("nightly-value.edn" "nightly.log")
```

`:require-value true` catches a chain that quietly produced `nil`:

```clojure
(try (spouts/spill (b/grab nil) :out :none :require-value true)
     (catch Exception e (ex-message e)))
;; => "spill: the bucket's value is nil, but :require-value is true. Pass :require-value false to allow a nil value."
```

## With other bucket functions

`spill` returns the value, so it ends a `->` chain of
[`pass`](pass.md), [`stir-in`](stir-in.md) and [`recover`](recover.md)
directly:

```clojure
(-> (b/grab "kiwi:2")
    (b/pass shop/checkout)
    (b/recover (fn [_errors] (b/grab {:status :needs-review})))
    (spouts/spill :out :none))
;; => {:status :needs-review}
```

## See also

[`drain-*`](drains.md) take one part without printing ·
[`print`](print.md) · [`serialize-bucket`](serialize-bucket.md) ·
[index](README.md)
