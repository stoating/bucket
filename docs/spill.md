# `spill`

`spill` is the end of a chain: it prints or saves what happened, then
returns the value, so the rest of the program can use it.

## What this page calls

- `legacy/order-total`: existing code. It returns the total of order
  lines, printing each line it prices, and throws for a fruit it has no
  price for.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `spouts/spill`: the function this page is about.
- `slurp`, `println`: read the files `spill` wrote, and show them.

## How `spill` works

```clojure no-run
(spouts/spill bucket)
(spouts/spill bucket :out :stdout)
(spouts/spill bucket :out :file :error-out :both :dir "out/run" :name "nightly")
```

`spill` prints the parts of the bucket in this order: id, name, logs,
meta, errors, value, whole bucket. Each part goes to `:none`, `:stdout`,
`:file` or `:both`:

| Option | Default | Choices / meaning |
|---|---|---|
| `:out` | `:both` | where value, logs and errors go |
| `:value-out` `:log-out` `:error-out` | `:out` | override `:out` for one part |
| `:meta-out` `:id-out` `:name-out` `:bucket-out` | `:none` | turn on the other parts |
| `:exit` | `:continue` | on errors: `:continue`, or `:success` / `:fail` to end the process |
| `:dir` | per part | directory for every file |
| `:name` | bucket name, else id | base file name |
| `:timestamp?` | `true` | prefix file names with a timestamp |
| `:require-value` | `false` | throw when the value is `nil` |

What each part looks like on stdout:
- **logs**: one line per entry, `<time> - <LEVEL> :<text>`, indented to
  show nesting. An entry holds its nesting level (`:depth`; a traced
  call's body is one level deeper than its `-->` line), and each level is
  printed as 4 spaces, or `:spacing` spaces;
- **errors**: only when there are any, as `error i/n (<kind>): <message>`
  (the kind is `reported`, `thrown` or `misuse`, see
  [error entries](the-bucket.md#error-entries)), then where it came from,
  its data, and for an exception its stack trace;
- **value**: under `=== Bucket Value ===`, pretty-printed;
- secrets are redacted everywhere.

With `:exit :fail`, a failed bucket ends the process with status 1: a
script run by cron or CI then reports the failure. Only use it in scripts.

## Before: the legacy code

Legacy code prints as it goes and returns a value. The output is
scattered over the console, without times, and is gone once it scrolls
away:

```clojure
(legacy/order-total ["apple:4" "pear:2"])
;; => 3.5
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x pear
```

## After: with `spill`

Spill the bucket of a wrapped call to stdout: the trace, then the value,
which is also returned:

```clojure
(-> (wrap legacy/order-total ["apple:4" "pear:2"])  ;; call order-total: a new bucket with the result and trace
    (spouts/spill :out :stdout))                    ;; print logs, errors and value; return the value
;; => 3.5
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:4" "pear:2"]]
;;   ... INFO    :    pricing 4 x apple
;;   ... INFO    :    pricing 2 x pear
;;   ... INFO    :    returning: 3.5
;;   ... INFO    :<-- legacy.shop/order-total
;;   === Bucket Value ===
;;   3.5
```

`:spacing` sets the spaces per nesting level:

```clojure
(-> (wrap legacy/order-total ["apple:4" "pear:2"])  ;; call order-total: a new bucket with the result and trace
    (spouts/spill :out :stdout :spacing 2))         ;; print with 2 spaces per level; return the value
;; => 3.5
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :  args: [["apple:4" "pear:2"]]
;;   ... INFO    :  pricing 4 x apple
;;   ... INFO    :  pricing 2 x pear
;;   ... INFO    :  returning: 3.5
;;   ... INFO    :<-- legacy.shop/order-total
;;   === Bucket Value ===
;;   3.5
```

In a script, write the same to files instead. With `:out :file`, the
logs go to `<name>.log`, the errors to `<name>.err` and the value to
`<name>-value.edn`; only the value's path is printed:

```clojure
(-> (wrap legacy/order-total ["apple:4" "kiwi:2"])                                ;; call order-total: a failed bucket with the trace
    (spouts/spill :out :file :dir "out/docs" :name "nightly" :timestamp? false))  ;; write each part to a file; return the value
;; => nil
;; prints:
;;   Value written to: out/docs/nightly-value.edn

(println (slurp "out/docs/nightly.log"))  ;; the logs, as spill wrote them
;; prints:
;;   ... INFO    :--> legacy.shop/order-total
;;   ... INFO    :    args: [["apple:4" "kiwi:2"]]
;;   ... INFO    :    pricing 4 x apple
;;   ... INFO    :    pricing 2 x kiwi
;;   ... INFO    :<-- legacy.shop/order-total

(println (slurp "out/docs/nightly.err"))  ;; the errors
;; prints:
;;   error 1/1 (thrown): ExceptionInfo: no price for kiwi
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...
```

Ask for the other parts by name:

```clojure
(-> (b/grab {:sku "pear"} :name "order-7" :meta {:channel "web"})     ;; a new bucket with a name and meta
    (spouts/spill :out :stdout :name-out :stdout :meta-out :stdout))  ;; print the name and meta too
;; => {:sku "pear"}
;; prints:
;;   === Bucket Name ===
;;   "order-7"
;;   === Bucket Metadata ===
;;   {:channel "web"}
;;   === Bucket Value ===
;;   {:sku "pear"}
```

`:require-value true` catches a chain that quietly produced `nil`:

```clojure
(-> (b/grab nil)                                    ;; a new bucket holding nil
    (spouts/spill :out :none :require-value true))  ;; a nil value is a mistake here: throws
;; throws: ExceptionInfo: spill: the bucket's value is nil, but :require-value is true. Pass :require-value false to allow a nil value.
```

## See also

[`drain-*`](drains.md) take one part without printing ·
[`print`](print.md) · [`serialize-bucket`](serialize-bucket.md) ·
[exporting](export.md) (`:format` and `:trace-out`: JSON lines, ECS,
OpenTelemetry) · [index](README.md)
