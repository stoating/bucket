# `print`

`print` shows the whole bucket, every key, as it is stored: useful when
you want to see the raw map rather than [`spill`](spill.md)'s formatted
report.

## What this page calls

- `legacy/check-email`: existing code. It returns the user when they have
  an email.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `secret/mark`: marks a value as secret.
- `b/print`: the function this page is about.

## Signature and options

```clojure no-run
(b/print bucket & options)   ; prints the whole bucket, secrets redacted
```

Options come after the bucket, in pairs:

| Option | Default | What it does |
|---|---|---|
| `:out` | `:both` | Where it goes: `:stdout`, `:file`, `:both` or `:none`. |
| `:dir` | `out/<name>` | The directory for the file; `./bucket` for a bucket without a name. |
| `:name` | the bucket's name, else its id | The base of the file name: the file is `<name>-bucket.edn`. |
| `:timestamp?` | `true` | Start the file name with a timestamp. |

## How `print` works

1. **Hide secrets**: marked values and flagged keys become `<redacted>`.
2. **Print the map** under `=== Bucket ===`, pretty-printed: `:id`,
   `:meta`, `:value`, `:logs` (each entry with its `:time`, `:level`,
   `:depth` and message, or the data of a recorded call) and `:errors`,
   then `:name` if there is one.
3. **Or write it** to `<name>-bucket.edn` (`:out :file`), in `out/<name>/`
   for a named bucket unless `:dir` says otherwise, and print the path.

`:out` is `:both` (default), `:stdout`, `:file` or `:none`. `print`
returns `nil`.

## Before: the legacy code

```clojure
(legacy/check-email ann)
;; => {:name "Ann", :email "ann@example.com", :age 34}
```

## After: with `print`

```clojure
(-> (wrap legacy/check-email ann)  ;; call check-email: a new bucket with the result and trace
    (b/print :out :stdout))        ;; print every key of the bucket
;; prints:
;;   === Bucket ===
;;   {:id "...",
;;    :meta {},
;;    :value {:name "Ann", :email "ann@example.com", :age 34},
;;    :logs
;;    [{:depth 0,
;;      :time ...,
;;      :level :info,
;;      :value nil,
;;      :kind :enter,
;;      :fn "legacy.signup/check-email",
;;      :call {:event :enter, :fn "legacy.signup/check-email"}}
;;     {:depth 1,
;;      :time ...,
;;      :level :info,
;;      :value [{:name "Ann", :email "ann@example.com", :age 34}],
;;      :kind :args,
;;      :fn "legacy.signup/check-email"}
;;     {:depth 1,
;;      :time ...,
;;      :level :info,
;;      :value "email ok for Ann",
;;      :kind :output,
;;      :fn "legacy.signup/check-email"}
;;     {:depth 1,
;;      :time ...,
;;      :level :info,
;;      :value {:name "Ann", :email "ann@example.com", :age 34},
;;      :kind :return,
;;      :fn "legacy.signup/check-email"}
;;     {:depth 0,
;;      :time ...,
;;      :level :info,
;;      :value nil,
;;      :kind :exit,
;;      :fn "legacy.signup/check-email",
;;      :call {:event :exit, :fn "legacy.signup/check-email"}}],
;;    :errors []}
```

Each log entry holds its nesting level, `:depth`: a traced call's body is
one level deeper than its `-->` line, so an entry appended after a `-->`
line (marked `:call {:event :enter ...}`) goes one level in, and any other
entry stays at the level of the one before it. Spaces only appear when
the logs are printed: 4 per level, or the `:spacing` of the standard
[log function](logging.md#what-is-printed-log-functions).

Secrets stay hidden in the printout:

```clojure
(-> (b/grab {:user "Ann" :card (secret/mark "4242 4242 4242 4242")})  ;; a bucket holding a secret
    (b/print :out :stdout))                                           ;; print every key; the secret is redacted
;; prints:
;;   === Bucket ===
;;   {:id "...",
;;    :meta {},
;;    :value {:user "Ann", :card <redacted>},
;;    :logs [],
;;    :errors []}
```

Written to a file instead:

```clojure
(-> (b/grab ann :name "signup-7")                            ;; a new bucket named signup-7
    (b/print :out :file :dir "out/docs" :timestamp? false))  ;; write it to a file named after it
;; prints:
;;   Bucket written to: out/docs/signup-7-bucket.edn
```

## See also

[`spill`](spill.md) · [`serialize-bucket`](serialize-bucket.md) ·
[index](README.md)
