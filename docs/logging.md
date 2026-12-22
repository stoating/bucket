# Logging

Steps log what they did by adding entries to a bucket's `:logs`. This page
shows the level helpers, nesting, `log/filter`, the recording functions
that decide what `wrap` and `fill` record, and the log functions that
decide what is printed of the logs.

## What this page calls

- `b/grab`: makes a bucket.
- `log/info`, `log/warning`, `log/error`, `log/log`: add a log entry to a
  bucket or to a vector of entries.
- `log/filter`: keeps the entries that match.
- `log/combine`, `log/chronological`: combine several buckets' logs (the
  `:logs-fn` of `gather`, `pour-in`, `bucketize` and `wrap`).
- `b/gather`: combines buckets into one.
- `log/standard`, `log/pipeline`, `log/without`, `log/only`, `log/each`,
  `log/limited`, `log/note-passed`, `log/render`, `log/indented`: log functions and the
  parts they are made of.
- `log/enter-line`, `log/exit-line`: the standard `-->` and `<--` lines.
- `record/standard`: the standard recording function.
- `wrap`: calls a function and records the call.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(log/log sink message & options)       ; => sink, with an entry appended
(log/info sink message & options)      ; also log/debug, log/warning, log/error, log/critical
(log/filter sink & criteria)           ; => sink, keeping the entries that match
(log/combine & log-vectors)            ; => one log vector, in order, shared history once
(log/chronological & log-vectors)      ; => log/combine, sorted by :time

(log/standard & options)               ; => the standard log function
(log/pipeline & parts)                 ; => one log function, the parts left to right
```

`sink` is a bucket or a vector of log entries, and the message always
comes second. The options of `log/log` (the level helpers take the same,
except `:level`):

| Option | Default | What it does |
|---|---|---|
| `:level` | `:info` | The entry's level: `:debug`, `:info`, `:warning`, `:error` or `:critical`. |
| `:depth` | the last entry's | The nesting level. You rarely set it: an entry takes the depth of the one before it, and `wrap` and `fill` nest the lines of each call for you. |
| `:check-secrets?` | `false` | Hide what looks like a password, key or token: a text message is replaced whole with `* log redacted *`; in data, only the values that look secret become `<redacted>`, keys kept. `true` checks strictly (a word that contains one counts, so "compass" is hidden), `:lenient` only whole secret words ("password", "api key"). |
| `:call` | none | Marks the entry as the start or end of a traced call. `wrap` and `fill` set it; your own entries don't need it. |

## How it works

The level helpers (`log/debug`, `log/info`, `log/warning`, `log/error`,
`log/critical`) append an entry to a bucket, or to a plain vector of log
entries. The message always comes second, and options follow it in
pairs.

```clojure
(-> (b/grab 42)                           ;; a new bucket holding 42
    (log/info "loaded the answer")        ;; the same bucket, with an info entry
    (log/warning "it is a little large")  ;; and a warning
    (spouts/spill))          ;; print the bucket; return its value
;; => 42
;; prints:
;;   ... INFO    :loaded the answer
;;   ... WARNING :it is a little large
;;   === Bucket Value ===
;;   42
```

You don't set the nesting yourself: the lines `wrap` and `fill` record
inside a call are nested under its `-->` line, and print indented.

`log/error` adds a line at level error. It does **not** fail the bucket:
use [`fail`](fail.md) or `:errors` for that.

```clojure
(-> (b/grab 42)                     ;; a new bucket holding 42
    (log/error "disk almost full")  ;; the same bucket, with an error-level line
    b/failed?)
;; => false
```

`log/log` takes the level as an option, `:info` by default:

```clojure
(-> []
    (log/log "processing started")
    (log/log "be careful" :level :warning)
    (->> (map (juxt :level :value))))
;; => ([:info "processing started"] [:warning "be careful"])
```

`:check-secrets? true` replaces a text message that looks like it holds a
password, key or token with `* log redacted *`: in free text there is no
telling which word is the secret. A message that is data keeps its shape:
the value of each key named like a secret, and each string that looks like
one, becomes `<redacted>`, so `{:password "pw" :user "ann"}` is kept as
`{:password <redacted>, :user "ann"}`. It errs towards hiding:
"monkey business" holds "key" and is hidden. `:check-secrets? :lenient`
counts only whole secret words, so it hides "the password is hunter2" and
keeps "monkey business". Either way it's a heuristic, not a
guarantee: mark values or flag keys (see [Secrets](secrets.md)) when you
know what is secret.

## Filtering

`log/filter` keeps the entries that match every criterion. Each criterion
is a `[comparison target]` pair:

| Criterion | Comparisons | Target |
|---|---|---|
| `:level` | `:lte`, `:gte`, `:eq` | `:debug` < `:info` < `:warning` < `:error` < `:critical` |
| `:depth` | `:lte`, `:gte`, `:eq` | a nesting level (a whole number) |
| `:time` | `:lte`, `:gte`, `:eq` | an inst (`Instant`, `java.util.Date`) or epoch millis; `nil` is now |
| `:value` | `:eq` (matches), `:neq` (doesn't) | a regex, or a string turned into one. A value that isn't text is matched by its printed form: `42` matches `"4"` |

A target of the wrong kind, or a string that isn't a valid regex, throws
when `log/filter` is called.

```clojure
(-> (b/grab 42)                                                 ;; a new bucket holding 42
    (log/info "heartbeat")                                      ;; the same bucket, with an info entry
    (log/warning "slow response")                               ;; and a warning
    (log/info "done")                                           ;; and another info entry
    (log/filter :level [:gte :info] :value [:neq #"heartbeat"])  ;; the same bucket, keeping the entries that match
    :logs
    (->> (map :value)))
;; => ("slow response" "done")
```

## Combining buckets' logs

When `gather`, `gather-with`, `pour-in`, `bucketize` or `wrap` combine
several buckets, their `:logs-fn` is called with each bucket's log vector,
in order. The default, `log/combine`, keeps them all, writing history the
buckets share (the entries at the start of two of them that are the same,
as when both came from one parent bucket) once, where it first appears;
`log/chronological` also sorts them by `:time`. Any function of the log
vectors works, `log/filter` included:

```clojure
(let [early (b/grab 1 :logs [{:depth 0 :time 2 :level :info :value "second"}])
      late (b/grab 2 :logs [{:depth 0 :time 1 :level :warning :value "first"}])]
  [(->> (b/gather [early late]) :logs (map :value))                                    ;; log/combine: bucket order
   (->> (b/gather [early late] :logs-fn log/chronological) :logs (map :value))         ;; sorted by :time
   (->> (b/gather [early late]
                  :logs-fn (fn [& logs] (log/filter (apply log/combine logs) :level [:gte :warning])))
        :logs
        (map :value))])
;; => [("second" "first") ("first" "second") ("first")]
```

## What is recorded: recording functions

`wrap`, `fill` and skipped steps record entries as data: what happened
(`:kind`: `:enter`, `:args`, `:output`, `:return`, `:exit`, `:skip`), in
which function (`:fn`), and the values. The `-->` and `<--` entries of a
call are always recorded. What is kept of its arguments (`:args`), the
lines it printed (`:output`) and what it returned (`:return`) is chosen
by a **recording function**, `wrap`'s and `fill`'s `:record-fn`: a
function of one entry, holding the value as it is, returning the entry to
record (its `:value` changed or not, and `:limits` to cut it to) or nil to
leave it out. Whatever it returns, the value is then copied, mutable
values frozen (`#atom {...}`), and its secrets redacted, so no recording
function can let one through. Without it, `wrap` and `fill` use
`(record/standard)`, which keeps every value whole:

| Option | Default | What it does |
|---|---|---|
| `:args?` | `true` | Record the arguments. |
| `:output?` | `true` | Record what the call prints. |
| `:return?` | `true` | Record the returned value. |
| `:limits` | none | Cut the values when recorded, as `log/standard`'s `:limits` cut them when printed (a map, or `{:args {...} :return {...}}` per kind), and `:realize`: `:never` (lazy values recorded as `<lazy, unrealized>`), `:shown` or `:all` (the whole value is realized, so an exception inside a lazy result fails the call). |

A large value cut when recorded keeps the bucket small, wherever its logs
go later:

```clojure
(-> (wrap {:record-fn (record/standard :output? false             ;; no printed lines
                                       :limits {:max-items 2})}   ;; and short values
          legacy/register ann)
    (spouts/spill :stdout [:logs :errors]))
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", ... +1}]
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", ... +2}
;;   ... INFO    :<-- legacy.signup/register
```

A recording function that throws doesn't stop the call: its entry says
`<could not be logged: ...>`. Realizing a value under `:realize :all`
that throws fails a `wrap`ped call, as `:realize` promises.

## What is printed: log functions

What is printed of the recorded entries is chosen where they are printed,
by a **log function**:
a function of the log entries returning the entries to print. `spill` and
`log/print` take one as `:log-fn`; without it they use the standard one,
`(log/standard)`, which turns each entry into its line:

```clojure
(def registered (wrap legacy/register ann))  ;; one traced call: a new bucket

(->> (:logs registered)
     ((log/standard))      ;; the standard log function: entries to lines
     (map :value))
;; => ("--> legacy.signup/register" "args: [{:name \"Ann\", :email \"ann@example.com\", :age 34}]" "email ok for Ann" "age ok for Ann" "creating account for Ann" "returning: {:name \"Ann\", :email \"ann@example.com\", :age 34, :active? true}" "<-- legacy.signup/register")
```

`log/standard` has five knobs:

| Option | Default | What it does |
|---|---|---|
| `:limits` | the defaults | How far the `args:` and `returning:` values are cut, over the defaults: a map of some of `:max-items` 25, `:max-depth` 6, `:max-string` 200, `:max-lines` 40, `:max-chars` 4000 (`nil` turns one off), or `false` for no limits. `{:args {...} :return {...}}` sets each line's apart. |
| `:note-passed?` | `true` | Show `returning: (passing previous result)` when a call only hands up the collection its last nested traced call returned, printed just above. |
| `:spacing` | `4` | Spaces per nesting level in text lines (a traced call's body is one level deeper than its `-->` line). |
| `:enter-fn` | `log/enter-line` | The text of a traced call's `-->` line: a function of its `:enter` entry (`:fn` is the call's name), returning the text. |
| `:exit-fn` | `log/exit-line` | The text of its `<--` line: a function of its `:exit` entry (`:fn`, `:caller`, the traced call it returns to, and `:threw?`), returning the text. |

```clojure
(-> registered
    (spouts/spill :stdout [:logs :errors]
                  :log-fn (log/standard :limits {:max-items 2})))  ;; at most 2 items of each value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", ... +1}]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", ... +2}
;;   ... INFO    :<-- legacy.signup/register
```

To print less, put a filter in front of the standard one with
`log/pipeline`: `log/without` leaves out entries of some kinds
(`:enter`, `:args`, `:output`, `:return`, `:exit`, `:skip`), `log/only`
keeps those that meet `log/filter`'s criteria:

```clojure
(-> registered
    (spouts/spill :stdout [:logs :errors]
                  :log-fn (log/pipeline (log/without :args :return)  ;; no values
                                        (log/standard))))            ;; the rest as usual
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/register
```

Only the printed logs change: the bucket keeps every entry, so the same
logs can be printed one way to the console and another to a file.

`:enter-fn` and `:exit-fn` change how a call's start and end read; the
defaults, `log/enter-line` and `log/exit-line`, can be called from your own
to keep part of them:

```clojure
(-> registered
    (spouts/spill :stdout [:logs]
                  :log-fn (log/pipeline (log/without :args :return)
                                        (log/standard :enter-fn (fn [entry] (str "start " (:fn entry)))
                                                      :exit-fn (fn [entry] (str (log/exit-line entry) " done"))))))
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :start legacy.signup/register
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/register done
```

`log/standard` itself is the parts `log/note-passed`, `log/limited`,
`log/render` (entries to lines) and `log/indented` joined by
`log/pipeline`; they, and `log/each` (a function of one entry, returning
it, changed or not, or nil to leave it out), are there for the rare log
function the knobs can't make.

## See also

[The bucket](the-bucket.md) · [`log-metrics`](log-metrics.md) ·
[`collect-logs`](collect-logs.md) · [`spill`](spill.md) · [index](README.md)
