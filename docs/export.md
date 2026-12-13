# Exporting: JSON lines, ECS and OpenTelemetry

A bucket's logs and errors print as text by default, for people to read.
Log pipelines and tracing tools want structured data instead. The
`:format` option of [`spill`](spill.md) (and of `log/print` and
`error/handle`) writes them in one of three standard formats, and
`:trace-out` writes the calls [`wrap`](wrap.md) and [`fill`](fill.md)
traced as OpenTelemetry spans. `bucket.export` gives the same data as maps.

## What this page calls

- `legacy/parse-line`, `legacy/order-total`: existing code. They take and
  return plain values, print as they go, and throw on bad input.
- `wrap`: calls a function and returns a bucket with the call traced.
- `b/with-funnels`, `b/fill`: trace the calls a function makes into a
  namespace (see [`with-funnels`](with-funnels.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value; `:format` and `:trace-out` are the options this page is about.
- `export/logs`, `export/errors`, `export/traces`: the same data as maps.

## How it works

```clojure no-run
(spouts/spill b :format :json-lines)  ; logs and errors as JSON lines; also :ecs, :otel
(spouts/spill b :trace-out :file)     ; also the calls, as OpenTelemetry spans
(export/logs b :ecs)                  ; the data, as maps
```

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
   And `:trace-out` writes an OTLP traces document: the root span and the
   call spans, the entries logged inside a call as its events, and status
   ERROR (with the reason) for a call or bucket that failed.

Files get the `.jsonl` extension: `<name>-logs.jsonl`,
`<name>-errors.jsonl`, `<name>-traces.jsonl`. Only logs and errors change
format: with `:out :stdout`, add `:value-out :none` for output that is only
JSON lines.

Formats that don't fit: the NCSA Common and Combined Log Formats describe
HTTP requests (client address, request line, status, bytes sent), which a
bucket doesn't have.

## Before: the legacy code

```clojure
(legacy/parse-line "pear:two")
;; throws: ExceptionInfo: bad quantity in "pear:two"
```

## After: with `:format`

Plain JSON lines, one per log entry and error:

```clojure
(-> (wrap legacy/parse-line "pear:two")  ;; call parse-line: it throws; a failed bucket with the trace
    (spouts/spill :out :stdout           ;; print the logs and errors as JSON lines; return the value
                  :value-out :none
                  :format :json-lines))
;; => nil
;; prints:
;;   {"time":"...","level":"info","message":"--> legacy.shop/parse-line","depth":0,"bucket_id":"...","trace_id":"...","span_id":"...","call":{"event":"enter","function":"legacy.shop/parse-line"}}
;;   {"time":"...","level":"info","message":"args: [\"pear:two\"]","depth":1,"bucket_id":"...","trace_id":"...","span_id":"..."}
;;   {"time":"...","level":"info","message":"<-- legacy.shop/parse-line","depth":0,"bucket_id":"...","trace_id":"...","span_id":"...","call":{"event":"exit","function":"legacy.shop/parse-line","error":"ExceptionInfo: bad quantity in \"pear:two\""}}
;;   {"time":"...","level":"error","message":"ExceptionInfo: bad quantity in \"pear:two\"","bucket_id":"...","trace_id":"...","span_id":"...","error":{"kind":"thrown","type":"clojure.lang.ExceptionInfo","message":"bad quantity in \"pear:two\"","stack_trace":"clojure.lang.ExceptionInfo: bad quantity in \"pear:two\"\n{:line \"pear:two\"}...","ex_data":"{:line \"pear:two\"}"}}
```

The same as ECS documents, for Elasticsearch and Kibana:

```clojure
(-> (wrap legacy/parse-line "pear:two")  ;; call parse-line: it throws; a failed bucket with the trace
    (spouts/spill :out :stdout           ;; print the logs and errors as ECS JSON lines; return the value
                  :value-out :none
                  :format :ecs))
;; => nil
;; prints:
;;   {"@timestamp":"...","log.level":"info","message":"--> legacy.shop/parse-line","ecs.version":"8.11.0","log.logger":"bucket","trace.id":"...","span.id":"...","bucket.id":"...","bucket.depth":0,"bucket.call.event":"enter","bucket.call.function":"legacy.shop/parse-line"}
;;   {"@timestamp":"...","log.level":"info","message":"args: [\"pear:two\"]","ecs.version":"8.11.0","log.logger":"bucket","trace.id":"...","span.id":"...","bucket.id":"...","bucket.depth":1}
;;   {"@timestamp":"...","log.level":"info","message":"<-- legacy.shop/parse-line","ecs.version":"8.11.0","log.logger":"bucket","trace.id":"...","span.id":"...","bucket.id":"...","bucket.depth":0,"bucket.call.event":"exit","bucket.call.function":"legacy.shop/parse-line","bucket.call.error":"ExceptionInfo: bad quantity in \"pear:two\""}
;;   {"@timestamp":"...","log.level":"error","message":"ExceptionInfo: bad quantity in \"pear:two\"","ecs.version":"8.11.0","log.logger":"bucket","trace.id":"...","span.id":"...","error.type":"clojure.lang.ExceptionInfo","error.message":"bad quantity in \"pear:two\"","error.stack_trace":"clojure.lang.ExceptionInfo: bad quantity in \"pear:two\"\n{:line \"pear:two\"}...","bucket.id":"...","bucket.error.ex_data":"{:line \"pear:two\"}"}
```

## After: with `:trace-out`

The call as OpenTelemetry spans: the bucket is the root span, the call to
`parse-line` its child, and the lines logged inside the call that child's
events.

```clojure
(-> (wrap legacy/parse-line "pear:2")              ;; call parse-line: a new bucket with the result and trace
    (spouts/spill :out :none :trace-out :stdout))  ;; print only the traces; return the value
;; => {:sku "pear", :qty 2}
;; prints:
;;   {"resourceSpans":[{"resource":{"attributes":[{"key":"service.name","value":{"stringValue":"unknown_service"}}]},"scopeSpans":[{"scope":{"name":"bucket"},"spans":[{"traceId":"...","spanId":"...","name":"bucket","kind":1,"startTimeUnixNano":"...","endTimeUnixNano":"...","attributes":[{"key":"bucket.id","value":{"stringValue":"..."}}],"events":[],"status":{"code":0}},{"traceId":"...","spanId":"...","parentSpanId":"...","name":"legacy.shop/parse-line","kind":1,"startTimeUnixNano":"...","endTimeUnixNano":"...","attributes":[{"key":"code.function","value":{"stringValue":"legacy.shop/parse-line"}}],"events":[{"timeUnixNano":"...","name":"args: [\"pear:2\"]","attributes":[{"key":"log.level","value":{"stringValue":"info"}}]},{"timeUnixNano":"...","name":"returning: {:sku \"pear\", :qty 2}","attributes":[{"key":"log.level","value":{"stringValue":"info"}}]}],"status":{"code":0}}]}]}]}
```

Nested calls become nested spans. With funnels, [`fill`](fill.md) traces
every call `order-total` makes into `legacy.shop`; each span's parent is
the call it was made in:

```clojure
(b/with-funnels ['legacy.shop]                                          ;; funnel legacy.shop while this runs
  (fn []
    (let [order (b/fill {:name "order"} legacy/order-total ["plum:1"])  ;; call order-total: a new bucket named order, every funneled call traced
          spans (-> (export/traces order)                               ;; its calls as an OTLP traces document
                    (get-in [:resourceSpans 0 :scopeSpans 0 :spans]))
          names (into {} (map (juxt :spanId :name)) spans)]
      (map (fn [span] [(:name span) (names (:parentSpanId span))]) spans))))
;; => (["order" nil] ["legacy.shop/order-total" "order"] ["legacy.shop/parse-line" "legacy.shop/order-total"] ["legacy.shop/line-total" "legacy.shop/order-total"] ["legacy.shop/unit-price" "legacy.shop/line-total"])
```

## See also

[`spill`](spill.md) · [`wrap`](wrap.md) · [`fill`](fill.md) ·
[`with-funnels`](with-funnels.md) · [index](README.md)
