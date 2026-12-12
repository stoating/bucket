# `print`

`print` shows the whole bucket, every key, as it is stored: useful when
you want to see the raw map rather than [`spill`](spill.md)'s formatted
report.

## What this page calls

- `legacy/parse-line`: existing code. It turns `"pear:2"` into
  `{:sku "pear" :qty 2}`.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `secret/mark`: marks a value as secret.
- `b/print`: the function this page is about.

## How `print` works

```clojure no-run
(b/print bucket)
(b/print bucket :out :both :dir "..." :name "..." :timestamp? true)
```

1. **Hide secrets**: marked values and flagged keys become `<redacted>`.
2. **Print the map** under `=== Bucket ===`, pretty-printed: `:id`,
   `:meta`, `:value`, `:logs` (each entry with its `:time`, `:level`,
   `:depth` and text) and `:errors`, then `:name` if there is one.
3. **Or write it** to `<name>-bucket.edn` (`:out :file`), in `out/<name>/`
   for a named bucket unless `:dir` says otherwise, and print the path.

`:out` is `:both` (default), `:stdout`, `:file` or `:none`. `print`
returns `nil`.

## Before: the legacy code

```clojure
(legacy/parse-line "pear:2")
;; => {:sku "pear", :qty 2}
```

## After: with `print`

```clojure
(-> (wrap legacy/parse-line "pear:2")  ;; call parse-line: a new bucket with the result and trace
    (b/print :out :stdout))            ;; print every key of the bucket
;; prints:
;;   === Bucket ===
;;   {:id "...",
;;    :meta {},
;;    :value {:sku "pear", :qty 2},
;;    :logs
;;    [{:depth 0,
;;      :time ...,
;;      :level :info,
;;      :value "--> legacy.shop/parse-line",
;;      :call {:event :enter, :fn "legacy.shop/parse-line"}}
;;     {:depth 1,
;;      :time ...,
;;      :level :info,
;;      :value "args: [\"pear:2\"]"}
;;     {:depth 1,
;;      :time ...,
;;      :level :info,
;;      :value "returning: {:sku \"pear\", :qty 2}"}
;;     {:depth 0,
;;      :time ...,
;;      :level :info,
;;      :value "<-- legacy.shop/parse-line",
;;      :call {:event :exit, :fn "legacy.shop/parse-line"}}],
;;    :errors []}
```

Each log entry holds its nesting level, `:depth`: a traced call's body is
one level deeper than its `-->` line, so an entry appended after a `-->`
line (marked `:call {:event :enter ...}`) goes one level in, and any other
entry stays at the level of the one before it. Spaces only appear when
the logs are printed: 4 per level, or `:spacing` of
[`spill`](spill.md) and `log/print`.

Secrets stay hidden in the printout:

```clojure
(-> (b/grab {:user "ann" :card (secret/mark "4242 4242 4242 4242")})  ;; a bucket holding a secret
    (b/print :out :stdout))                                           ;; print every key; the secret is redacted
;; prints:
;;   === Bucket ===
;;   {:id "...",
;;    :meta {},
;;    :value {:user "ann", :card <redacted>},
;;    :logs [],
;;    :errors []}
```

Written to a file instead:

```clojure
(-> (b/grab {:sku "pear"} :name "order-7")                   ;; a new bucket named order-7
    (b/print :out :file :dir "out/docs" :timestamp? false))  ;; write it to a file named after it
;; prints:
;;   Bucket written to: out/docs/order-7-bucket.edn
```

## See also

[`spill`](spill.md) · [`serialize-bucket`](serialize-bucket.md) ·
[index](README.md)
