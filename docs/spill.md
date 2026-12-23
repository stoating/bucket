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
- `spouts/throw-when`: makes a throw function, for `:throw-fn`.
- `slurp`, `println`: read the files `spill` wrote, and show them.

## Signature and options

```clojure no-run
(spouts/spill bucket & options)   ; prints the parts asked for; => the bucket's value
(spouts/path & options)           ; => a path function, for :file's :path
(spouts/throw-when)               ; => the standard throw function, for :throw-fn: never throws
(spouts/throw-when when)          ; => one throwing on :error, :nil or :error-or-nil
```

Options come after the bucket, in pairs. Two of them say what goes
where: `:stdout` and `:file`, each a map, or just its vector of parts:

| Option | Default | What it does |
|---|---|---|
| `:stdout` | `{:parts [:logs :errors :value] :format :text}` | What is printed to stdout. |
| `:file` | `{:parts [] :format :json-lines :path (spouts/path)}` | What is written to files, one file per part, and where: none by default. |
| `:log-fn` | `(log/standard)` | A log function, `(fn [entries] entries)`: what is printed of the logs, in every format and in the traces (see [Logging](logging.md#what-is-printed-log-functions)). The standard one turns recorded calls into their lines and cuts large values. Only the printed logs change: the whole bucket keeps every entry. |
| `:error-fn` | `(error/standard)` | An error function, `(fn [errors] errors)`: what is printed of the errors, in every format and in the traces. The standard one prints 5 frames of each stack trace (`(error/standard :max-frames 20)`, or `:all`); the rest becomes one line, `... N more frames`. |
| `:error-exit` | `nil` | When the bucket has errors, end the process with this exit status (0 to 255) once everything is printed; `nil` keeps running. Only for scripts. |
| `:throw-fn` | `(spouts/throw-when)` | A throw function, `(fn [bucket] ...)`: what is done last, once everything is printed. It throws to stop the caller, or returns so `spill` gives the value. The standard one never throws; `(spouts/throw-when :error)` throws an `ExceptionInfo` describing the errors when the bucket has any, `:nil` when the value is nil, `:error-or-nil` for either (the errors first). A script's step stops there and the process goes on (unlike `:error-exit`). |

In `:stdout` and `:file`:

| Key | What it does |
|---|---|
| `:parts` | The parts, in a vector. `[]` sends nothing there: `:stdout []` prints nothing. |
| `:format` | How logs and errors are written: `:text`, or `:json-lines`, `:ecs` or `:otel` (see [Exporting](export.md)). The other parts are EDN, the traces JSON. |
| `:path` | `:file` only: a path function, taking `{:bucket :part :ext :time}` (`:time` is the moment of the spill, the same for every part) and returning the file's path. |

`(spouts/path)`, the standard path function, writes each part to
`<dir>/<timestamp>-<name>-<part>.<ext>`, with three knobs:

| Option | Default | What it does |
|---|---|---|
| `:dir` | `"."` | The directory: the working directory by default. |
| `:name` | the bucket's name, else its id | The base of the file names. |
| `:timestamp?` | `true` | Start the file names with the time of the spill. |

The parts are the bucket's keys, `:id`, `:name`, `:logs`, `:meta`,
`:errors`, `:value` and any other key it has, and two more: `:bucket`, the
whole bucket, and `:traces`, the calls `wrap` and `fill` recorded as an
OpenTelemetry traces document (see [Exporting](export.md)).

## How `spill` works

`spill` prints the parts of the bucket in this order, whatever the order
of the vectors: id, name, logs, meta, errors, value, the bucket's other
keys, whole bucket, traces. Each part goes to stdout, then to its file,
as `:stdout` and `:file` list it; then `spill` returns the value.

What each part looks like on stdout:
- **logs**: one line per entry, `<time> - <LEVEL> :<text>` (a data
  message, a map or a vector, pretty-printed, its lines under its start), indented to
  show nesting. An entry holds its nesting level (`:depth`; a traced
  call's body is one level deeper than its `-->` line), and each level is
  printed as 4 spaces, or `(log/standard :spacing n)`'s `n`;
- **errors**: only when there are any, as `error i/n (<kind>): <message>`
  (the kind is `reported`, `thrown`, `invalid` or `misuse`, see
  [error entries](the-bucket.md#error-entries)), then where it came from,
  its data, and for an exception its stack trace (as the error function
  cuts it: 5 frames by default);
- **value**, and any other key: under `=== Bucket Value ===` (`=== Bucket Meta ===`, ...), pretty-printed;
- with `:log-fn`, the logs are printed as it returns them: to leave out
  the deeper levels of a trace, `(log/pipeline (log/only :depth [:lte 1]) (log/standard))`;
- with `:error-fn`, the errors are printed as it returns them: to leave
  out bucket's own reports of misuse, `(error/pipeline (error/without :misuse) (error/standard))`;
- secrets are redacted everywhere, whatever the log and error functions
  return.

In files, logs and errors are JSON lines by default (`<name>-logs.jsonl`,
`<name>-errors.jsonl`), for a log pipeline to read; as text, `.log`. The
other parts are EDN files (`<name>-value.edn`). Each file's path is
printed.

With `:error-exit 1`, a failed bucket ends the process with status 1: a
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
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
;;   email ok for Dee
;;   age ok for Dee
;;   creating account for Dee
```

## After: with `spill`

Spill the bucket of a wrapped call to stdout: the trace, then the value,
which is also returned:

```clojure
(-> (wrap legacy/register-all [ann dee])  ;; call register-all: a new bucket with the result and trace
    (spouts/spill))          ;; print logs, errors and value; return the value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;   {:name "Dee", :email "dee@example.com", :age 52}]]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    email ok for Dee
;;   ... INFO    :    age ok for Dee
;;   ... INFO    :    creating account for Dee
;;   ... INFO    :    returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

The standard log function's `:spacing` sets the spaces per nesting level:

```clojure
(-> (wrap legacy/register-all [ann dee])  ;; call register-all: a new bucket with the result and trace
    (spouts/spill :log-fn (log/standard :spacing 2)))  ;; print with 2 spaces per level; return the value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :  args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;   {:name "Dee", :email "dee@example.com", :age 52}]]
;;   ... INFO    :  email ok for Ann
;;   ... INFO    :  age ok for Ann
;;   ... INFO    :  creating account for Ann
;;   ... INFO    :  email ok for Dee
;;   ... INFO    :  age ok for Dee
;;   ... INFO    :  creating account for Dee
;;   ... INFO    :  returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

In a script, write the same to files instead, here as text for people to
read, in a directory and under a name of your own:

```clojure
(-> (wrap legacy/register-all [ann bob])                  ;; call register-all: a failed bucket with the trace
    (spouts/spill :stdout []                              ;; write each part to a text file; return the value
                  :file {:parts [:logs :errors :value]
                         :format :text
                         :path (spouts/path :dir "out/docs" :name "nightly" :timestamp? false)}))
;; => nil
;; prints:
;;   Logs written to: out/docs/nightly-logs.log
;;   Errors written to: out/docs/nightly-errors.log
;;   Value written to: out/docs/nightly-value.edn

(println (slurp "out/docs/nightly-logs.log"))  ;; the logs, as spill wrote them
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;   {:name "Bob", :age 40}]]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/register-all

(println (slurp "out/docs/nightly-errors.log"))  ;; the errors
;; prints:
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
```

Only the errors, with one frame of each stack trace:

```clojure
(-> (wrap legacy/register-all [ann bob])                   ;; call register-all: a failed bucket with the trace
    (spouts/spill :stdout [:errors]               ;; print only the errors; return the value
                  :error-fn (error/standard :max-frames 1)))
;; => nil
;; prints:
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   {:name "Bob"}
;;    at legacy.signup$check_email.invokeStatic (...)
;;       ... ... more frames
```

Ask for the other parts by name:

```clojure
(-> (b/grab ann :name "signup-7" :meta {:channel "web"})              ;; a new bucket with a name and meta
    (spouts/spill :stdout [:name :logs :meta :errors :value]))  ;; print the name and meta too
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   === Bucket Name ===
;;   "signup-7"
;;   === Bucket Meta ===
;;   {:channel "web"}
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}
```

`:throw-fn (spouts/throw-when :error)` stops a script at a step that
failed, after printing it, and gives the value when it didn't:

```clojure
(-> (b/grab nil)                                      ;; a new bucket holding nil
    (b/fail "the tag v1.0.0 already exists")          ;; the same bucket, failed
    (spouts/spill :stdout [:errors]
                  :throw-fn (spouts/throw-when :error)))  ;; print its errors, then throw for them
;; prints:
;;   error 1/1 (reported): the tag v1.0.0 already exists
;; throws: ExceptionInfo: spill: the bucket failed: the tag v1.0.0 already exists
```

`:nil` catches a chain that quietly produced `nil`; `:error-or-nil` does
both:

```clojure
(-> (b/grab nil)                                            ;; a new bucket holding nil
    (spouts/spill :stdout [] :throw-fn (spouts/throw-when :nil)))  ;; a nil value is a mistake here: throws
;; throws: ExceptionInfo: spill: the bucket's value is nil
```

A throw function is any function of the bucket, so one of your own can
throw what your program catches:

```clojure
(-> (b/grab nil)                                             ;; a new bucket holding nil
    (b/fail "no such user")                                  ;; the same bucket, failed
    (spouts/spill :stdout []
                  :throw-fn (fn [bucket]
                              (when (b/failed? bucket)
                                (throw (ex-info "not found" {:status 404}))))))  ;; print nothing; throw for the failure
;; throws: ExceptionInfo: not found
```

## See also

[`drain-*`](drains.md) take one part without printing ·
[`print`](print.md) · [`serialize-bucket`](serialize-bucket.md) ·
[exporting](export.md) (`:format` and `:traces`: JSON lines, ECS,
OpenTelemetry) · [index](README.md)
