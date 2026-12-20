# Using, testing and monitoring bucket code

Phase 4: once buckets are in, help the user rely on them. That means tests
that pin the new behaviour, everyday ways to look inside a bucket, and
getting logs, errors and traces to wherever the user watches production.

Contents
1. Testing
2. Using it day to day (REPL and debugging)
3. Monitoring in production
4. Before shipping: secrets and volume checklist

## 1. Testing

Test the three things a bucket promises: the value, the errors, and the
story.

```clojure
(ns app.checkout-test
  (:require [clojure.test :refer [deftest is testing]]
            [bucket :as b]
            [bucket.spouts :as spouts]
            [app.checkout :as checkout]))

(defn messages [bucket] (map :message (spouts/drain-errors bucket)))
(defn log-lines [bucket] (map :value (spouts/drain-logs bucket)))

(deftest checkout-succeeds
  (let [result (checkout/run "apple:4")]
    (is (not (b/failed? result)))
    (is (= 2.0 (:total (spouts/drain-value result))))
    (is (some #{"priced 4 x apple at 0.5"} (log-lines result)))))

(deftest checkout-fails-with-a-reason
  (let [result (checkout/run "kiwi:2")]
    (is (b/failed? result))
    (is (= ["no price for kiwi"] (messages result)))
    (testing "later steps were skipped and said so"
      (is (some (fn [line] (re-find #"^skipped " line)) (log-lines result))))))
```

Guidelines:
- **Test the failure paths.** That's where bucket changes behaviour: errors
  that used to be exceptions are now values. Check that the right message
  and data are in `:errors`, and that the steps after the failure were
  skipped.
- **Batches:** check that *every* bad input is reported. Each error carries
  `:bucket`, the id of the input's bucket.
- **Don't compare whole buckets.** Ids and `:time` change on every run.
  Compare values, error messages and log `:value`s.
- **No files from tests.** `spill` writes none by default; don't give it
  `:file` parts in tests. Use `:stdout []` to print nothing, or capture the
  output with `with-out-str` when the printed form is what you're testing.
- **Tracing in fixtures:** `b/with-tracing` keeps a failing test from leaving
  vars traced for the rest of the run.
- **Characterization tests before a refactor:** trace the old code with
  `fill`, assert on the calls made and the value, then refactor and keep
  the test green. Traced entries are data (`:kind`, `:fn`, `:value`), so
  assert on those rather than on printed `-->` text:

  ```clojure
  (defn calls [bucket]
    (->> (spouts/drain-logs bucket)
         (filter (fn [entry] (= :enter (:kind entry))))
         (map :fn)))

  (deftest invoice-total-calls
    (b/with-tracing ['legacy.billing]
      (fn []
        (let [result (b/fill legacy.billing/invoice-total {:country "DE" :net 100})]
          (is (= 119.0 (spouts/drain-value result)))
          (is (= ["legacy.billing/invoice-total" "legacy.billing/vat"]
                 (calls result)))))))
  ```

  What a call returned is the `:value` of its `:kind :return` entry.
  `log-lines` above suits steps written for bucket, whose own log
  messages are text.
- **Run the user's suite** after each step of the plan, with their command
  (`clojure -M:test`, `lein test`, `bb test`, kaocha...), and report the
  counts before and after.

## 2. Using it day to day

In the REPL:

```clojure
(spouts/spill b)                       ; the whole story, no files
(b/print b :out :stdout)                            ; logs, errors, meta and value
(log/filter b :level [:gte :warning])               ; only warnings and worse
(->> (spouts/drain-logs b)                          ; only the entries of one function
     (filter (fn [entry] (= "app.billing/invoice" (:fn entry)))))
(spouts/spill b :stdout [:logs]                     ; only the printed lines that match
              :log-fn (log/pipeline log/render (log/only :value [:eq #"app.billing"]) (log/indented 4)))
(bucket.spouts.extra/summarize b)                 ; counts and value type
```

Debugging a bad result in unfamiliar code: trace the namespaces involved,
`fill` the entry point with the failing input, and read the trace. The
`threw` markers on `<--` lines show where an exception started and which
calls it passed through.

```clojure
(b/with-tracing ['app.billing 'app.tax]
  (fn []
    (-> (b/fill app.billing/invoice bad-input)
        (spouts/spill :stdout [:logs :errors]))))
```

Narrow the trace by tracing single vars (`#'app.tax/rate`), and by
printing with lower limits when the arguments are huge
(`:log-fn (log/standard :limits {:max-items 5})`).

## 3. Monitoring in production

Choose by where the user already looks. Ask if you don't know.

| They use | Send |
|---|---|
| stdout collected by a platform (Kubernetes, Heroku, systemd/journald) | `(spouts/spill b :stdout {:parts [:logs :errors] :format :json-lines})` |
| Elasticsearch / Kibana / Filebeat | `:format :ecs` in `:stdout` or `:file`, files under a `spouts/path` `:dir` that Filebeat watches |
| an OpenTelemetry Collector | `:format :otel` for logs, `:file [:traces]` (or `:stdout`) for spans; or build from `bucket.export/logs`, `errors`, `traces` and post them |
| an existing logging library (tools.logging, timbre, mulog) | forward `drain-logs` / `drain-errors` entries to it after each unit of work (see patterns.md section 7) |
| cron / CI jobs | `spill :file {:parts [:logs :errors :value] :path (spouts/path :dir "logs/<job>" :name "<job>")} :error-exit 1`: files with a timestamp per run, and a failing exit status the scheduler can alert on |

What to alert on:
- **The failure itself:** a failed bucket at the end of a unit of work (a
  request, a job run, a message). Error records are at level `error` in
  every structured format, and a failed job exits 1 with `:error-exit 1`.
- **Error counts and rates:** `(count (spouts/drain-errors b))`, or
  `(bucket.spouts.extra/log-metrics b)` for counts per level and time
  span. Emit these as metrics if the user has a metrics system.
- **Skips:** `WARNING skipped ...` lines mean steps didn't run. A sudden
  rise points at an upstream failure.
- **Slow calls:** OTLP spans from the `:traces` part carry start and end times per
  traced call, so a tracing UI (Jaeger, Tempo, Honeycomb) shows where the
  time went. A bucket is one trace and its id is the trace id, so put the
  bucket id (`drain-id`) in user-facing error responses to make reports
  traceable.

Correlate with `:meta` (request id, tenant, job id) and `:name`. Both appear
in the exported records.

## 4. Before shipping: secrets and volume

- Mark secrets (`secret/mark`) where they enter the program, and flag secret
  keys (`secret/flag-keys! :password :token :conn-str`) at startup, before
  any traced call.
- Remember what isn't redacted: a function's *returned* secret in `:value`,
  and flagged keys inside text a function prints itself.
- `wrap` records args and return values whole, as copies with secrets
  redacted, and cuts them when printed. For big payloads, record them cut
  (`{:record-fn (record/standard :limits {:max-items 5})}`) or without
  them (`(record/standard :args? false :return? false)`), print with lower
  limits (`:log-fn (log/standard :limits {:max-items 5})`), leave the values
  out of what is printed (`(log/pipeline (log/without :args :return)
  (log/standard))`), give the var a `:bucket/show-return` view, or don't trace
  hot or bulky calls.
- Tracing costs microseconds per wrapped call. Keep it out of tight loops,
  and measure if in doubt.
- Traced vars in production: only if the user wants them. Calls outside `fill`
  pay one check, but direct-linked builds won't trace anyway.
- Clean up file output: `spill` to files makes one set of files per run, so
  agree on a directory (`spouts/path`'s `:dir`) and a retention policy with the user.
