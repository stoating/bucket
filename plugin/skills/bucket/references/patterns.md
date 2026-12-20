# Bucket patterns

Recipes for code written with bucket. Each is short and runnable once the
requires below are loaded. Adapt names and style to the user's codebase.

```clojure
(require '[bucket :as b]
         '[bucket.log :as log]
         '[bucket.spouts :as spouts]
         '[bucket.wrap :refer [wrap wrap-ns]]
         '[bucket.log.secret :as secret]
         '[bucket.error :as error]
         '[bucket.record :as record]
         '[clojure.string :as str])
```

Contents
1. Writing a step
2. A pipeline
3. A batch: every failure, or keep what worked
4. Validation that reports every problem
5. Fallbacks and retries with `recover`
6. Scripts and scheduled jobs
7. An HTTP handler or other long-running service
8. Crossing the boundary to code that doesn't know buckets
9. Context in `:meta`
10. Combining buckets with `pour-in`
11. Structured logs and traces (JSON lines, ECS, OpenTelemetry)
12. Testing code that returns buckets

## 1. Writing a step

A step takes a plain value and returns a bucket. It logs what it decided and
puts a failure in `:errors` with enough data to act on.

```clojure
(defn parse-line
  "Step: \"apple:4\" -> a bucket holding {:sku \"apple\" :qty 4}."
  [line]
  (let [[sku qty-text] (str/split line #":")
        qty (some-> qty-text parse-long)]
    (if qty
      (-> (b/grab {:sku sku :qty qty})
          (log/info (str "parsed " line)))
      (b/grab nil :errors [{:message (str "bad quantity in " (pr-str line))
                            :line line
                            :reason :bad-quantity}]))))
```

- Use a map error with a `:message` and data (or `ex-info`) when something
  downstream (`recover`, an HTTP status mapping) needs to branch on it. Use a
  plain string when a person only needs to read it.
- Throwing inside a step is fine too, since it becomes an error. Returning
  an error is clearer, though, and keeps the data structured.
- `log/error` adds a log *line* at level error. It does not fail the bucket.
- A function that doesn't need to log or fail should stay plain: call it
  with `stir-in`.

## 2. A pipeline

```clojure
(def checkout (b/brigade parse-line price))   ; a step made of steps

(-> (checkout "apple:4")
    (b/stir-in add-shipping)                  ; plain function
    (b/pass (b/step legacy/reserve-stock))    ; existing code: its println lines become logs
    (b/pass (wrap charge-card))               ; existing code, traced
    (spouts/spill))
```

`b/step` is the light way to put existing code in a pipeline: what it
prints becomes log lines and what it throws becomes the error, with no
trace lines. `wrap` adds the trace (`-->`, `args:`, `returning:`, `<--`).
Use `b/trace` to add one to a step written for bucket.

Once a step fails, the rest are skipped and each skip is logged as
`skipped pass my.ns/charge-card: the bucket has 1 error`. To let one step run
anyway (cleanup, audit), give it `:continue-if (constantly true)`, or a
predicate on each error entry such as `error/reported?`.

## 3. A batch

Every failure, each tagged with the bucket it came from:

```clojure
(def batch (b/gather-with checkout ["apple:4" "kiwi:2" "pear:two"]))

(b/failed? batch)                            ; => true
(map :message (spouts/drain-errors batch))   ; every problem, not just the first
```

Keep what worked and set the rest aside:

```clojure
(let [results (map checkout lines)
      done (remove b/failed? results)
      failed (filter b/failed? results)]
  {:done (map spouts/drain-value done)
   :failed (mapcat spouts/drain-errors failed)})
```

`gather` does the same for buckets you already have. Pass
`:errors-fn (fn [& es] (first (filter seq es)))` or `:logs-fn (constantly [])`
to keep less.

**Tagging errors with their input.** A gathered error says only
`from bucket: 01m9...`, even when the buckets are named. People need to know
which row failed, so put it into the error. `recover` with a handler that
re-fails with tagged errors does this for every error a row's pipeline
produced, whichever step it came from:

```clojure
(defn tag-errors
  "Re-fail with each error naming its row."
  [row errors]
  (b/grab nil :errors (mapv (fn [e] (assoc e :row row :message (str "row " row ": " (:message e))))
                            errors)))

(defn process [[row line]]
  (-> (checkout line)
      (b/recover (partial tag-errors row))))   ; only runs when the row failed

(b/gather-with process (map-indexed vector lines))
;; errors: "row 1: no price for kiwi", "row 2: bad quantity in \"pear:two\""
```

## 4. Validation that reports every problem

One rule: `b/check`. It fails the bucket with an `:invalid` error when
the predicate rejects the value, and any predicate works (malli's
`m/validator`, spec's `s/valid?`, a plain fn):

```clojure
(-> (b/grab order)
    (b/check (m/validator Order) :explain (m/explainer Order))   ; :data holds the explanation
    (b/pass place-order))                                         ; skipped when invalid
```

Every rule at once: check each against the same value and gather. The
result fails with all the problems, or holds the value:

```clojure
(def rules [[(comp seq :lines) "order has no lines"]
            [:customer-id      "order has no customer"]])

(defn validate [order]
  (-> (b/gather (map (fn [[valid? message]]
                       (b/check (b/grab order) valid? :message message))   ; one bucket per rule
                     rules))
      (b/stir-in (fn [_] order))))                                          ; all passed: the order

(map (juxt :kind :message) (spouts/drain-errors (validate {:lines []})))
;; => ([:invalid "order has no lines"] [:invalid "order has no customer"])
```

Because the errors are `:invalid`, a caller can handle bad input with
`(b/recover b reject :recover-if error/invalid?)` without hiding bugs.

## 5. Fallbacks and retries with `recover`

```clojure
;; a default
(-> (wrap Long/parseLong "n/a")
    (b/recover (fn [_errors] (b/grab 0))))

;; only for failures the code reported: exceptions and misuse stay failures
(-> (fetch-user id)
    (b/recover (fn [_errors] (b/grab guest-user))
               :recover-if error/reported?))

;; only for some errors: any other error leaves the bucket failed
(-> (fetch-user id)
    (b/recover (fn [_errors] (b/grab guest-user))
               :recover-if (fn [e] (= 404 (:status (ex-data (:exception e)))))))

;; retry: every attempt is traced in the logs
(let [fetch (fn [] (wrap flaky-fetch 7))]
  (-> (fetch)
      (b/recover (fn [_] (fetch)))
      (b/recover (fn [_] (fetch)))))
```

The handler gets the errors vector; `:recover-if` gets one entry at a time and must
accept every error for the handler to run. An `ex-info` error keeps the
exception under `:exception`, so its data is at `(ex-data (:exception e))`. A
map error is the map itself. Every entry has a `:kind`: `:reported` (your
code put it there, `ex-info` included), `:thrown` (bucket caught it),
`:invalid` (a `b/check` failed, or an exception marked
`:bucket.error/invalid true`)
or `:misuse` (bucket was called wrongly). `:recover-if error/invalid?` handles
bad input without hiding bugs.

## 6. Scripts and scheduled jobs

```clojure
(defn -main [& paths]
  (-> (b/gather-with import-file paths)
      (spouts/spill :file {:parts [:logs :errors :value] :path (spouts/path :dir "out/import" :name "nightly")}
                    :error-exit 1)))
;; out/import/<timestamp>-nightly-logs.jsonl, -errors.jsonl (when failed), -value.edn
;; exits with status 1 when anything failed
```

`:error-exit 1` calls `System/exit`, so use it only at the very end of a
script. Never use it in a REPL, a library, or a test.

`spill` prints 5 frames of each exception's stack trace. Files may want them
all, a console less. Print a summary, put the details in files (every
frame, with `:error-fn (error/standard :max-frames :all)`), then exit:

```clojure
(defn report! [result]
  (let [errors (spouts/drain-errors result)]
    (println (str (count (spouts/drain-value result)) " rows, " (count errors) " failed"))
    (doseq [e errors]
      (println "  FAILED" (:message e)))))

(defn -main [& paths]
  (let [result (b/gather-with import-file paths)]
    (report! result)                                    ; short, for the console
    (spouts/spill result :stdout []                      ; everything, for later
                  :file {:parts [:logs :errors :value] :path (spouts/path :dir "logs/import" :name "nightly")}
                  :error-exit 1
                  :error-fn (error/standard :max-frames :all))))
```

## 7. An HTTP handler or other long-running service

In a service, don't let `spill` write files per request, and don't exit.
Turn the bucket into a response, and send its logs where the service's logs
go:

```clojure
(defn status-of [errors]
  (if (some (fn [e] (= :not-found (:reason e))) errors) 404 422))

(defn respond [bucket]
  (spouts/spill bucket :stdout {:parts [:logs] :format :json-lines})  ; one JSON line per entry
  (if (b/failed? bucket)
    {:status (status-of (spouts/drain-errors bucket))
     :body   {:errors (map :message (spouts/drain-errors bucket))}}
    {:status 200 :body (spouts/drain-value bucket)}))

(defn handler [request]
  (-> (b/grab request :meta {:request-id (random-uuid)})
      (b/pass parse-order)
      (b/pass place-order)
      respond))
```

Never put raw exception messages from `:errors` into a public response
without checking them first: they can leak internals. Map them to safe
messages.

If the service already uses a logging library, forward the entries after the
request instead:

```clojure
(require '[clojure.tools.logging :as tlog])

(defn forward-logs! [bucket]
  (doseq [{:keys [level value]} (spouts/drain-logs bucket)]
    (tlog/log ({:critical :fatal :warning :warn} level level) value)))
```

## 8. Crossing the boundary

From a bucket back to code that expects plain values or exceptions:

```clojure
(defn value-or-throw [bucket]
  (if (b/failed? bucket)
    (throw (ex-info "failed" {:errors (map :message (spouts/drain-errors bucket))}))
    (spouts/drain-value bucket)))
```

From a result-map convention into buckets:

```clojure
(defn result->bucket [{:keys [ok error]}]
  (if error (b/grab nil :errors [error]) (b/grab ok)))
```

Use `bucketize` to lift a plain multi-argument function so it takes buckets:
`((b/bucketize +) (b/grab 1) 2)`.

## 9. Context in `:meta`

```clojure
(b/grab order :name (str "order-" (:id order)) :meta {:request-id rid :tenant t})
```

Meta merges through `pass`, `gather` and `wrap` (later wins). Combine it
another way per call with `:meta-fn`, e.g. `:meta-fn (fn [m & _] m)` to keep
the first. `:name` names the files `spill`
writes and appears in exports.

## 10. Combining with `pour-in`

```clojure
(-> order-bucket
    (spouts/pour-in shipping-bucket))        ; maps merge; order's id continues
(spouts/pour-in (b/grab 41) (b/grab inc))    ; a function value is applied: 42
```

## 11. Structured logs and traces

```clojure
(spouts/spill b :stdout {:parts [:logs :errors] :format :json-lines})  ; pipe to a collector
(spouts/spill b :stdout [] :file {:parts [:logs :errors] :format :ecs :path (spouts/path :dir "logs")})  ; Elastic Common Schema
(spouts/spill b :stdout [] :file [:traces])                        ; OTLP spans of wrap/fill calls
(bucket.export/traces b)                                            ; the same, as data
```

A bucket is one trace. Its id is the trace id, and each `wrap`/`fill` call is
a span nested under its caller.

## 12. Testing code that returns buckets

```clojure
(deftest checkout-test
  (let [ok (checkout "apple:4")]
    (is (not (b/failed? ok)))
    (is (= {:sku "apple" :qty 4 :total 2.0} (spouts/drain-value ok)))
    (is (= ["parsed apple:4" "priced 4 x apple at 0.5"]
           (map :value (spouts/drain-logs ok)))))
  (let [bad (checkout "kiwi:2")]
    (is (b/failed? bad))
    (is (= ["no price for kiwi"] (map :message (spouts/drain-errors bad))))))
```

- Ids and timestamps differ between runs. Compare values, error messages and
  log `:value`s, not whole buckets. Entries a `wrap` records hold data
  (`:kind`, `:fn`, the args or return as `:value`); test them by `:kind`,
  as in `operating.md` section 1. If you must compare buckets, `dissoc`
  `:id` and strip `:time` from entries.
- `spill` writes no files by default. In tests leave out `:file`, and use
  `:stdout []` or `with-out-str` to keep the output quiet.
- Wrap traces in `b/with-tracing` so a failing test can't leave vars
  traced.
