# Exporting: JSON lines, ECS and OpenTelemetry

A bucket's logs and errors print to stdout as text, for people to read,
and, when written to files, as JSON lines. Log pipelines and tracing tools want
structured data. The `:format` of [`spill`](spill.md)'s `:stdout` and `:file` (and of
`log/print` and `error/handle`) writes them in one of three standard
formats, and spill's `:traces` part writes the calls [`wrap`](wrap.md) and [`fill`](fill.md)
traced as OpenTelemetry spans. `bucket.export` gives the same data as maps.

## What this page calls

- `legacy/check-email`, `legacy/register-all`: existing code. They take
  and return users, print as they go, and throw when a check fails.
- `wrap`: calls a function and returns a bucket with the call traced.
- `b/with-tracing`, `b/fill`: trace the calls a function makes into a
  namespace (see [`with-tracing`](with-tracing.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value; `:format` and the `:traces` part are what this page is about.
- `export/logs`, `export/errors`, `export/traces`: the same data as maps.

## Signature and options

```clojure no-run
(spouts/spill bucket :stdout {:format f} & options)  ; logs and errors on stdout as structured lines (default :text)
(spouts/spill bucket :file {:parts [:logs :errors] :format f})  ; and in files (default :json-lines)
(spouts/spill bucket :file [:traces] & options)      ; the calls, as OpenTelemetry spans
(export/logs sink format)                        ; the log records, as data
(export/errors sink format)                      ; the error records, as data
(export/traces bucket)                           ; an OTLP traces document
```

`sink` is a bucket or a vector of entries. The other options of `spill`
are on its page ([`spill`](spill.md)). The formats:

| Format | What `export/logs` and `export/errors` return | In `spill` output |
|---|---|---|
| `:json-lines` | a vector of maps, one per entry | one JSON object per line |
| `:ecs` | a vector of maps in Elastic Common Schema | one JSON object per line |
| `:otel` | one OpenTelemetry (OTLP) document, or nil for no entries | one JSON line |

Errors have no time of their own: they get the time of the export.

## How it works

1. **Records.** Every log entry becomes a record: its time, level, message
   and nesting depth, the bucket's id and name, and for the `-->` and `<--` lines
   of a traced call, which call. Every error becomes one too: its message,
   and for an exception the class, stack trace and `ex-data`. Errors aren't
   timestamped, so they get the time of the export. Secrets stay hidden:
   messages were redacted when they were logged, and error data is redacted
   here.
2. **Spans.** A bucket is one trace. Its id is a ULID, 128 bits like an
   OpenTelemetry trace id, so it is used as the trace id (as hex). The
   bucket is the root span; each traced call (from its `-->` to its `<--`
   line) is a child span of the call it was made in. Every entry belongs
   to the innermost call open when it was logged, so each record carries a
   `trace.id` and a `span.id`, and a tracing tool can show a call's logs
   next to it.
3. **Formats.** The records are written in one of:
   - `:json-lines`: one plain JSON object per line, snake_case keys.
   - `:ecs`: one object per line with the field names of the [Elastic
     Common Schema](https://www.elastic.co/guide/en/ecs/current/index.html)
     (`@timestamp`, `log.level`, `message`, `error.stack_trace`, ...), and
     bucket's own fields under `bucket.*`.
   - `:otel`: one [OTLP JSON](https://opentelemetry.io/docs/specs/otlp/#json-protobuf-encoding)
     logs document on one line, as the OpenTelemetry Collector's file
     receiver reads it: severity numbers, the message as body, bucket's
     fields as attributes.
   And the `:traces` part writes an OTLP traces document: the root span and the
   call spans, the entries logged inside a call as its events, and status
   ERROR (with the reason) for a call or bucket that failed.

Files get the `.jsonl` extension: `<name>-logs.jsonl`,
`<name>-errors.jsonl`, `<name>-traces.jsonl`. Only logs and errors change
format: list only `:logs` and `:errors` for output that is only JSON lines.
`spill` writes files as JSON lines and stdout as text unless told
otherwise: each destination has its own `:format`,
`:stdout {:format :json-lines}`, `:file {:parts [:logs :errors] :format :ecs}`.

Formats that don't fit: the NCSA Common and Combined Log Formats describe
HTTP requests (client address, request line, status, bytes sent), which a
bucket doesn't have.

## Before: the legacy code

```clojure
(legacy/check-email bob)
;; throws: ExceptionInfo: no email for Bob
```

## After: with `:format`

Plain JSON lines, one per log entry and error:

```clojure
(-> (wrap legacy/check-email bob)  ;; call check-email: it throws; a failed bucket with the trace
    (spouts/spill :stdout {:parts [:logs :errors]  ;; print the logs and errors as JSON lines; return the value
                           :format :json-lines}))
;; => nil
;; prints:
;;   {"time":"...","level":"info","message":"--> legacy.signup/check-email","depth":0,"bucket_id":"...","trace_id":"...","span_id":"...","call":{"event":"enter","function":"legacy.signup/check-email"}}
;;   {"time":"...","level":"info","message":"args: [{:name \"Bob\", :age 40}]","depth":1,"bucket_id":"...","trace_id":"...","span_id":"..."}
;;   {"time":"...","level":"info","message":"<-- legacy.signup/check-email","depth":0,"bucket_id":"...","trace_id":"...","span_id":"...","call":{"event":"exit","function":"legacy.signup/check-email","error":"ExceptionInfo: no email for Bob"}}
;;   {"time":"...","level":"error","message":"ExceptionInfo: no email for Bob","bucket_id":"...","trace_id":"...","span_id":"...","error":{"kind":"thrown","type":"clojure.lang.ExceptionInfo","message":"no email for Bob","stack_trace":"clojure.lang.ExceptionInfo: no email for Bob\n{:name \"Bob\"}...","ex_data":"{:name \"Bob\"}"}}
```

The same as ECS documents, for Elasticsearch and Kibana:

```clojure
(-> (wrap legacy/check-email bob)  ;; call check-email: it throws; a failed bucket with the trace
    (spouts/spill :stdout {:parts [:logs :errors]  ;; print the logs and errors as ECS JSON lines; return the value
                           :format :ecs}))
;; => nil
;; prints:
;;   {"@timestamp":"...","log.level":"info","message":"--> legacy.signup/check-email","ecs.version":"8.11.0","log.logger":"bucket","trace.id":"...","span.id":"...","bucket.id":"...","bucket.depth":0,"bucket.call.event":"enter","bucket.call.function":"legacy.signup/check-email"}
;;   {"@timestamp":"...","log.level":"info","message":"args: [{:name \"Bob\", :age 40}]","ecs.version":"8.11.0","log.logger":"bucket","trace.id":"...","span.id":"...","bucket.id":"...","bucket.depth":1}
;;   {"@timestamp":"...","log.level":"info","message":"<-- legacy.signup/check-email","ecs.version":"8.11.0","log.logger":"bucket","trace.id":"...","span.id":"...","bucket.id":"...","bucket.depth":0,"bucket.call.event":"exit","bucket.call.function":"legacy.signup/check-email","bucket.call.error":"ExceptionInfo: no email for Bob"}
;;   {"@timestamp":"...","log.level":"error","message":"ExceptionInfo: no email for Bob","ecs.version":"8.11.0","log.logger":"bucket","trace.id":"...","span.id":"...","error.type":"clojure.lang.ExceptionInfo","error.message":"no email for Bob","error.stack_trace":"clojure.lang.ExceptionInfo: no email for Bob\n{:name \"Bob\"}...","bucket.id":"...","bucket.error.kind":"thrown","bucket.error.ex_data":"{:name \"Bob\"}"}
```

## After: with `:traces`

The call as OpenTelemetry spans: the bucket is the root span, the call to
`check-email` its child, and the lines logged inside the call that child's
events.

```clojure
(-> (wrap legacy/check-email ann)                  ;; call check-email: a new bucket with the result and trace
    (spouts/spill :stdout [:traces]))  ;; print only the traces; return the value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   {"resourceSpans":[{"resource":{"attributes":[{"key":"service.name","value":{"stringValue":"unknown_service"}}]},"scopeSpans":[{"scope":{"name":"bucket"},"spans":[{"traceId":"...","spanId":"...","name":"bucket","kind":1,"startTimeUnixNano":"...","endTimeUnixNano":"...","attributes":[{"key":"bucket.id","value":{"stringValue":"..."}}],"events":[],"status":{"code":0}},{"traceId":"...","spanId":"...","parentSpanId":"...","name":"legacy.signup/check-email","kind":1,"startTimeUnixNano":"...","endTimeUnixNano":"...","attributes":[{"key":"code.function","value":{"stringValue":"legacy.signup/check-email"}}],"events":[{"timeUnixNano":"...","name":"args: [{:name \"Ann\", :email \"ann@example.com\", :age 34}]","attributes":[{"key":"log.level","value":{"stringValue":"info"}}]},{"timeUnixNano":"...","name":"returning: {:name \"Ann\", :email \"ann@example.com\", :age 34}","attributes":[{"key":"log.level","value":{"stringValue":"info"}}]}],"status":{"code":0}}]}]}]}
```

Nested calls become nested spans. With traced vars, [`fill`](fill.md) traces
every call `register-all` makes into `legacy.signup`; each span's parent
is the call it was made in:

```clojure
(b/with-tracing ['legacy.signup]  ;; trace legacy.signup while this runs
  (fn []
    (let [signup (b/fill {:name "signup"} legacy/register-all [ann])  ;; call register-all: a new bucket named signup, every traced call traced
          spans (-> (export/traces signup)                            ;; its calls as an OTLP traces document
                    (get-in [:resourceSpans 0 :scopeSpans 0 :spans]))
          names (into {} (map (juxt :spanId :name)) spans)]
      (map (fn [span] [(:name span) (names (:parentSpanId span))]) spans))))
;; => (["signup" nil]
;;     ["legacy.signup/register-all" "signup"]
;;     ["legacy.signup/register" "legacy.signup/register-all"]
;;     ["legacy.signup/check-email" "legacy.signup/register"]
;;     ["legacy.signup/check-age" "legacy.signup/register"]
;;     ["legacy.signup/create-account" "legacy.signup/register"])
```

## See also

[`spill`](spill.md) · [`wrap`](wrap.md) · [`fill`](fill.md) ·
[`with-tracing`](with-tracing.md) · [index](README.md)
