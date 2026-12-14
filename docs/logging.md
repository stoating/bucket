# Logging

Steps log what they did by adding entries to a bucket's `:logs`. This page
shows the level helpers, nesting, and `log/filter`.

## What this page calls

- `b/grab`: makes a bucket.
- `log/info`, `log/warning`, `log/error`, `log/log`: add a log entry to a
  bucket or to a vector of entries.
- `log/filter`: keeps the entries that match.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(log/log sink message & options)       ; => sink, with an entry appended
(log/info sink message & options)      ; also log/debug, log/warning, log/error, log/critical
(log/filter sink & criteria)           ; => sink, keeping the entries that match
```

`sink` is a bucket or a vector of log entries, and the message always
comes second. The options of `log/log` (the level helpers take the same,
except `:level`):

| Option | Default | What it does |
|---|---|---|
| `:level` | `:info` | The entry's level: `:debug`, `:info`, `:warning`, `:error` or `:critical`. |
| `:depth` | the last entry's | The nesting level. You rarely set it: an entry takes the depth of the one before it, and `wrap` and `fill` nest the lines of each call for you. |
| `:check-secrets?` | `false` | Replace the whole message with `* log redacted *` when it looks like a password, key or token. |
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
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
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

`:check-secrets? true` replaces a message that looks like it holds a
password, key or token with `* log redacted *`. It's a heuristic, not a
guarantee: mark values or flag keys (see [Secrets](secrets.md)) when you
know what is secret.

## Filtering

`log/filter` keeps the entries that match every criterion. Each criterion
is a `[comparison target]` pair:

| Criterion | Comparisons | Target |
|---|---|---|
| `:level` | `:lte`, `:gte`, `:eq` | `:debug` < `:info` < `:warning` < `:error` < `:critical` |
| `:depth` | `:lte`, `:gte`, `:eq` | a nesting level |
| `:time` | `:lte`, `:gte`, `:eq` | an `Instant` or epoch millis |
| `:value` | `:eq` (matches), `:neq` (doesn't) | a regex, or a string turned into one |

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

## See also

[The bucket](the-bucket.md) · [`log-metrics`](log-metrics.md) ·
[`collect-logs`](collect-logs.md) · [`spill`](spill.md) · [index](README.md)
