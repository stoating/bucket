# Bringing bucket into an existing codebase

How to look at someone else's Clojure code, find where buckets help, and
apply them the way the user wants. The user decides how far to go: this page
gives you what you need to lay out the choices and carry out the one they
pick.

Contents
1. Survey the code
2. What each signal suggests
3. The four levels of adoption
4. Choosing per function
5. Mixing: some functions as buckets, some as another monad
6. Limits of tracing (read before promising a trace)
7. Rolling it out safely

## 1. Survey the code

Run the survey script from the skill directory on the target repo:

```bash
bash <skill-dir>/scripts/survey.sh /path/to/repo
```

It reports the build tool, whether bucket is already a dependency, whether
direct linking is on, the test setup, and one row per source file with counts
of `try`, `throw`/`ex-info`, printing, logging-library calls, I/O, loops,
`-main`, and multimethods/protocols. The counts tell you where to read first.
They don't tell you what to propose, so open the busiest files and read the
code before suggesting anything.

While reading, note for each candidate:
- **Who calls it.** If many callers depend on its return value or its
  exceptions, changing its contract is expensive. Observing it costs nothing.
- **What it does when it fails.** Throws, returns nil, returns
  `{:error ...}`, logs and carries on?
- **Side effects.** Prints, logs through a library, calls HTTP/DB, writes
  files.
- **Shape.** One-shot call, a pipeline of steps, a loop over many inputs, a
  `-main`.
- **Secrets.** Passwords, tokens, connection strings, card numbers in
  arguments or config maps.
- **Laziness.** Does it return `map`/`for`/`filter` results? Exceptions inside
  those fire later, when something consumes them, outside any trace.

## 2. What each signal suggests

| You see | It suggests |
|---|---|
| `try`/`catch` around each step of a sequence | rewrite as steps + `brigade`/`pass`: failures stop the rest and the skips are logged |
| a loop that stops at the first bad input, or collects errors by hand | `gather-with`: every failure, each tagged with its input |
| `println` debugging, or a logging library inside business logic | wrap/fill capture the printing; new steps log into the bucket with `log/info` |
| calls to HTTP clients, DBs, SDKs | `wrap` at the boundary: traced, exceptions as errors, secrets redacted |
| "why did this return that?" questions, hard-to-reproduce bugs | `trace!` + `fill`: the whole call tree with args and results, code unchanged |
| `-main`, cron jobs, CI scripts | end with `spill :error-exit 1` and a `:file` `:path` (`spouts/path :dir ... :name ...`): a record on disk and a failing exit status |
| fallback/default/retry logic in catch blocks | `recover` |
| `{:ok ..}`/`{:error ..}` result maps passed around by hand | buckets replace the convention; `pass` does the plumbing |
| need for logs in Elasticsearch / OpenTelemetry | spill's `:file {:parts [:logs :errors] :format :ecs}` (or `:otel`), the `:traces` part, or `bucket.export` |
| pure lookups whose callers just want "value or reason" | maybe not a bucket at all: an Either via `instrument-ns` (section 5) |

## 3. The four levels of adoption

From least to most invasive. A codebase can sit at different levels in
different places.

**Level 0: observe (`trace!` + `fill`).** No code changes. Trace the
namespaces of interest, call an entry point through `fill`, read the trace.
Good for debugging, onboarding to unfamiliar code, writing characterization
tests, and checking what a refactor must preserve. Typically done in a REPL
or a dev-only namespace (`dev/user.clj`), not shipped.

```clojure
(b/with-tracing ['legacy.billing 'legacy.tax]
  (fn []
    (-> (b/fill legacy.billing/invoice-total {:country "DE" :net 100})
        (spouts/spill))))
```

**Level 1: wrap at the boundary (`wrap`, `wrap-ns`, `(partial b/fill f)`).**
New code calls old code through wrappers and gets buckets back. Old callers
are untouched because the namespace itself is unchanged. Good for a new
pipeline that must use existing functions, and for third-party calls.

```clojure
(def legacy (wrap-ns 'legacy.shop))           ; {:parse-line <wrapped> ...}

(def checkout
  (b/brigade (:parse-line legacy)             ; traced, exceptions -> errors
             (:line-total legacy)))
```

`(b/step f)` is the lightest wrapper: printed lines become logs, exceptions
become errors, nothing else is recorded. `wrap` also traces the call (it is
`(b/bucketize (b/trace (b/step f)))`). `(partial b/fill f)` traces `f`
*and* every traced function it calls, which suits a legacy function with
interesting internals.

**Level 2: a bucket-returning facade.** Keep the old functions, add new ones
that return buckets with meaningful logs and errors (not just traces), and
move callers over one at a time. Write the facade functions as steps
(value → bucket).

**Level 3: rewrite as steps.** The functions themselves return buckets, log
what they decided, and put domain errors (with data) in `:errors` instead of
throwing. The best logs and error reports, but every caller changes. Usually
it's worth it only for the core pipeline, and only when the user wants it.

Bring the level up only as far as the user asked. If they want to *see* what
code does, stay at level 0 even if a rewrite looks tempting, and mention the
other levels as options, not as the plan.

## 4. Choosing per function

| Function | Usually | Why |
|---|---|---|
| a step in a business pipeline | wrap (L1) → step (L3) | the trace and short-circuiting pay off |
| an orchestrator calling the others | `fill` it (L0/L1), or rewrite as a `brigade` (L3) | its callees appear nested in the trace |
| a side-effecting boundary (HTTP, DB) | `wrap`, with its secret keys flagged | the record of the call is what you want when it breaks |
| a pure helper / predicate / lookup | leave it, or `stir-in` it | tracing it is noise; it rarely fails |
| a hot inner loop | leave it | wrap costs ~30 µs per call, bucketize ~8 µs, vs ns for a plain call |
| a multimethod / protocol method | trace its callers | trace! and wrap-ns skip them |
| a macro | leave it | can't be wrapped or traced |

## 5. Mixing: some functions as buckets, some as another monad

`monad.instrument/instrument-ns` takes any monad instance, so one file can be
instrumented several ways without editing it. For example, the order steps
become bucket steps while a price lookup becomes an Either:

```clojure
(require '[monad] '[monad.error] '[monad.instrument :as instrument])

(def either
  (reify
    monad/Monad
    (pure [_ value] [:right value])
    (bind [_ result f] (if (= :right (first result)) (f (second result)) result))
    monad.error/MonadError
    (throw-error [_ failure] [:left (if (instance? Throwable failure) (ex-message failure) failure)])
    (catch-error [_ result handler] (if (= :left (first result)) (handler (second result)) result))))

(def lookups (instrument/instrument-ns either 'legacy.shop))
((:unit-price lookups) "kiwi")        ; => [:left "no price for kiwi"]

(defn either->bucket [[side detail]]
  (if (= :right side) (b/grab detail) (b/grab nil :errors [detail])))
```

Use `wrap-ns` rather than `(instrument-ns bucket.core.monad/instance ...)`
for bucket code. It also accepts bucket arguments, nests and indents traces,
redacts secrets, and calls through the var.

## 6. Limits of tracing

Check these before you promise the user a trace:

- **Only calls through the var are seen.** Inlined functions (`+`, `inc`,
  most of `clojure.core`), code compiled with **direct linking**
  (`-Dclojure.compiler.direct-linking=true`, common in uberjar builds), local
  fns and `letfn` are invisible to `trace!`. Trace in a REPL or dev build.
- **Skipped:** macros, multimethods, protocol methods. `clojure.*` and
  bucket's own namespaces can't be traced.
- **Tracing is global**: every thread sees the changed vars. Use
  `with-tracing` in tests and scripts so it always undoes itself. Outside
  `fill`, a traced function costs one check per call.
- **Threads:** `fill` follows `future` and `pmap`; work handed to other
  executors (core.async, thread pools) isn't traced.
- **Laziness:** a lazy result isn't realized by logging. An exception inside
  it surfaces later, outside the bucket, and the bucket looks successful.
  Pass `{:record-fn (record/standard :limits {:realize :all})}` to
  `wrap`/`fill`, or `doall`/`vec` in the function.
- **Printing** is captured into the logs while wrapped/filled, so the console
  goes quiet. Pass `{:capture-stdout? false}` to `wrap` or `fill` if output
  must still reach the terminal.
- **Big values** are recorded whole (a copy) and cut when printed (never
  in the value). Adjust with the log function:
  `:log-fn (log/standard :limits {:max-items 5})` on `spill`. To keep the
  bucket small, cut them when recorded:
  `{:record-fn (record/standard :limits {:max-items 5})}`. For a function
  whose values are too big to copy, give its var a `:bucket/show-return`
  view (such as `count`), or leave it untraced.
- **Secrets** in arguments: mark them (`secret/mark`) or flag their keys
  (`secret/flag-keys!`, or bind `secret/*secret-keys*`) *before* the first
  traced call. Keys named like secrets and secret-looking text are
  redacted too, but that heuristic isn't a guarantee.

## 7. Rolling it out safely

- Add the dependency in a dev alias first if the user is only observing:
  `:dev {:extra-deps {io.github.stoating/bucket {:mvn/version "0.1.0"}}}`.
- Keep traced vars out of production code paths unless the user wants them
  there. A `dev/` namespace with `with-tracing` helpers is a good home.
- When a function's contract changes (it now returns a bucket), find every
  caller (`grep -rn "ns-alias/fn-name"`) and update them in the same change,
  or keep the old function and add a new one (level 2).
- Turn a fill trace into a characterization test: assert on
  `(map :value (spouts/drain-logs b))`, the log messages without
  timestamps, or on the value and `b/failed?`.
- Verify by running it: evaluate in the user's REPL or with
  `clojure -M -e`, and show the `spill` output to the user.
