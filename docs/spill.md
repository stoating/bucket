# `spill`

`spill` is the end of a chain: it prints or saves what happened, then
returns the value, so the rest of the program can use it.

## What this page calls

- `legacy/register-all`: existing code. It registers every user, printing
  each account it creates, and throws at the first user without an email
  or under 18.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `spouts/spill`: the function this page is about.
- `slurp`, `println`: read the files `spill` wrote, and show them.

## Signature and options

```clojure no-run
(spouts/spill bucket & options)   ; prints the parts asked for; => the bucket's value
```

Options come after the bucket, in pairs. Each output option takes
`:stdout`, `:file`, `:both` or `:none`:

| Option | Default | What it does |
|---|---|---|
| `:out` | `:both` | Where the value, logs and errors go, unless their own option says otherwise. It never turns on the meta, id, name, whole bucket or traces. |
| `:value-out` | `:out` | Where the value goes. |
| `:log-out` | `:out` | Where the logs go. |
| `:error-out` | `:out` | Where the errors go; printed only when there are any. |
| `:meta-out` | `:none` | Where the meta goes. |
| `:id-out` | `:none` | Where the id goes. |
| `:name-out` | `:none` | Where the name goes. |
| `:bucket-out` | `:none` | Where the whole bucket goes. |
| `:trace-out` | `:none` | Where the calls `wrap` and `fill` recorded go, as an OpenTelemetry traces document (see [Exporting](export.md)). |
| `:format` | `:text` | How logs and errors are written: `:text`, or `:json-lines`, `:ecs` or `:otel` (see [Exporting](export.md)). Structured files get the `.jsonl` extension. |
| `:spacing` | `4` | Spaces per nesting level in text log lines. |
| `:exit` | `:continue` | When the bucket has errors: `:continue`, or `:success` / `:fail`, which end the process with status 0 / 1. Only for scripts. |
| `:dir` | `out/<name>/` | The directory for every file; for a bucket without a name, `./value`, `./logs`, `./errors` and so on. |
| `:name` | the bucket's name, else its id | The base of the file names. |
| `:timestamp?` | `true` | Start the file names with a timestamp. |
| `:require-value` | `false` | Throw when the value is nil. |

## How `spill` works

`spill` prints the parts of the bucket in this order: id, name, logs,
meta, errors, value, whole bucket, traces. Each part goes where its
output option says (see the options above), then `spill` returns the
value.

What each part looks like on stdout:
- **logs**: one line per entry, `<time> - <LEVEL> :<text>`, indented to
  show nesting. An entry holds its nesting level (`:depth`; a traced
  call's body is one level deeper than its `-->` line), and each level is
  printed as 4 spaces, or `:spacing` spaces;
- **errors**: only when there are any, as `error i/n (<kind>): <message>`
  (the kind is `reported`, `thrown`, `invalid` or `misuse`, see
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
(legacy/register-all [ann dee])
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   creating account for Ann
;;   creating account for Dee
```

## After: with `spill`

Spill the bucket of a wrapped call to stdout: the trace, then the value,
which is also returned:

```clojure
(-> (wrap legacy/register-all [ann dee])  ;; call register-all: a new bucket with the result and trace
    (spouts/spill :out :stdout))          ;; print logs, errors and value; return the value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                            {:name "Dee", :email "dee@example.com", :age 52}]]
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    creating account for Dee
;;   ... INFO    :    returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;                                {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;    {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

`:spacing` sets the spaces per nesting level:

```clojure
(-> (wrap legacy/register-all [ann dee])     ;; call register-all: a new bucket with the result and trace
    (spouts/spill :out :stdout :spacing 2))  ;; print with 2 spaces per level; return the value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :  args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                          {:name "Dee", :email "dee@example.com", :age 52}]]
;;   ... INFO    :  creating account for Ann
;;   ... INFO    :  creating account for Dee
;;   ... INFO    :  returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;                              {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;    {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

In a script, write the same to files instead. With `:out :file`, the
logs go to `<name>.log`, the errors to `<name>.err` and the value to
`<name>-value.edn`; only the value's path is printed:

```clojure
(-> (wrap legacy/register-all [ann bob])                                          ;; call register-all: a failed bucket with the trace
    (spouts/spill :out :file :dir "out/docs" :name "nightly" :timestamp? false))  ;; write each part to a file; return the value
;; => nil
;; prints:
;;   Value written to: out/docs/nightly-value.edn

(println (slurp "out/docs/nightly.log"))  ;; the logs, as spill wrote them
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                            {:name "Bob", :age 40}]]
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/register-all

(println (slurp "out/docs/nightly.err"))  ;; the errors
;; prints:
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
```

Ask for the other parts by name:

```clojure
(-> (b/grab ann :name "signup-7" :meta {:channel "web"})              ;; a new bucket with a name and meta
    (spouts/spill :out :stdout :name-out :stdout :meta-out :stdout))  ;; print the name and meta too
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   === Bucket Name ===
;;   "signup-7"
;;   === Bucket Metadata ===
;;   {:channel "web"}
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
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
