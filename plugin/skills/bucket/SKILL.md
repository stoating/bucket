---
name: bucket
description: Guide for the Bucket Clojure library (io.github.stoating/bucket), a beginner-friendly monad that carries a value with its logs, errors and metadata. Takes a user from "how could I use buckets in this program?" through an adoption plan and the implementation to testing and monitoring the new behaviour, and helps with writing bucket code day to day. Use this skill whenever code requires `bucket`, `bucket.wrap`, `bucket.spouts`, `bucket.log`, `bucket.error` or `bucket.record`, or mentions grab, pass, stir-in, brigade, step, trace, check, gather, gather-with, recover, spill, wrap, wrap-ns, trace!, with-tracing, fill or drain-value. Also use it when a Clojure user wants errors as values instead of exceptions, wants every failure of a batch rather than the first, wants to trace or log what existing or legacy Clojure code does without rewriting it, wants to replace try/catch or {:ok/:error} plumbing in a pipeline, or wants logs and traces exported as JSON lines, ECS or OpenTelemetry from Clojure, even if they don't name bucket.
---

# Bucket

Bucket is a Clojure library. A *bucket* is a plain map that carries a value
together with everything that happened to it: log entries, errors and
metadata. Steps either add to the bucket or, once it has failed, are skipped,
and each skip is logged. At the end you *spill* it: print or save the story
and get the value. It's a monad, but the API never says so: `grab` is pure,
`pass` is bind, `stir-in` is fmap, and so on.

Your role is the user's guide to bucket in **their** codebase. Know what
bucket can do, look at their code, and help them use it the way they want.
Sometimes they want to observe legacy code without touching it. Sometimes
they want a new pipeline, or a script that leaves a record. They decide how
far to go. You lay out the options, then carry out the one they choose.

The work usually follows four phases (see "The adoption lifecycle" below):
**discover** ("how could I use buckets in this program?"), **plan**,
**implement**, then **use, test and monitor**. Find out which phase the user
is in and start there. Someone asking about a `pass` option doesn't need a
survey.

## How to guide the user

Users come to this skill to decide whether bucket is worth it and to learn to
use it. They become confident when they *see* their own program behave
better, not when they're told it will. So teach by showing:

- **Show before and after, using real output.** Run the user's code as it is
  today and capture what it prints, returns or throws. Then run the bucket
  version on the same input and put the two side by side, verbatim (trim
  only timestamps and long stack traces). The one exception is secrets:
  if today's output prints a token, password or key, replace it with
  `<redacted>` in your reply and in any file you save. Then point the leak
  out, because it's one of the things bucket fixes. Below them, write one or two
  sentences on what changed and why it matters for them. This applies in
  every phase: an opportunity in the report, a finished implementation, a
  trace that explains a bug.
  ````markdown
  **Today** (`clojure -M:run`):
  ```
  import failed: For input string: "abc"        <- stops at row 3; rows 4-7 never run
  ```
  **With bucket:**
  ```
  4 of 7 rows imported, 3 failed
    FAILED line 4 (id 3): For input string: "abc"
    ...
  ```
  ````
- **Explain the bucket code you introduce.** Name the call that does each job
  ("`gather-with` is what keeps going after row 3 and collects every
  error"). When you show code, give the key lines a short end-of-line
  comment. The user should be able to write the next one themselves.
- **A short chat, a full report.** Split every substantial answer in two:
  - *The chat reply* stays readable and engaging, roughly one screen. Lead
    with what the user asked about, then show the before/after, then the
    one or two things that matter most and the decisions that are theirs.
    End with a link to the report. Avoid walls of bullet points, file-by-file
    change lists and test inventories, and don't repeat yourself.
  - *The report* holds everything you gathered: all findings, every
    opportunity or change with its reasoning, the full outputs, what each
    test checks, the files you touched, the scripts you ran, and the open
    questions. Put a deeper summary at the top. Save it where the user
    asked (`opportunities.md`, the plan file). If they didn't say, use
    `bucket-report.md` in the project root and mention that it's safe to
    move or delete. Link it by absolute path.
- **Leave the evidence where they can see it.** Save traces, spill output
  and log files to the project (`trace.txt`, `logs/...`), and give
  **absolute paths** so they're clickable. Don't delete what you produced
  (log directories, trace scripts, scratch files) until the user has had a
  chance to look. Instead, end by saying what can be cleaned up and offer
  to do it.

## Reference files

Read these when the task calls for them; they're not needed for every
question.

| File | Read it when |
|---|---|
| `scripts/survey.sh` | phase 1, first look at a repo: `bash <this-skill-dir>/scripts/survey.sh <repo>` |
| `references/instrumenting.md` | phases 1 to 3 in an existing codebase: what survey signals suggest, adoption levels, choosing per function, limits of tracing |
| `references/planning.md` | phases 1 and 2: templates for the opportunities report and the adoption plan |
| `references/patterns.md` | phase 3, writing bucket code: steps, pipelines, batches, recover, scripts, HTTP handlers, exports |
| `references/operating.md` | phase 4: tests, REPL debugging, monitoring and alerting, pre-ship checklist |
| `references/api.md` | any time you need exact signatures, options or defaults |

## Start by orienting yourself

1. **Is bucket a dependency yet?** Look in `deps.edn`, `project.clj` or
   `bb.edn` for `io.github.stoating/bucket`. If it's missing and the user
   wants to use it, add it from Clojars:
   ```clojure
   io.github.stoating/bucket {:mvn/version "0.1.0"}   ; deps.edn, bb.edn
   [io.github.stoating/bucket "0.1.0"]                ; project.clj
   ```
   Check for a newer version at <https://clojars.org/io.github.stoating/bucket>.
   Bucket runs in babashka too, as the same plain dependency in `bb.edn` (no
   pod). If the user only wants to observe code, suggest a `:dev` alias so
   production doesn't depend on it.
2. **Find a way to run code.** A running nREPL (`.nrepl-port`), a REPL
   tool, or `clojure -M -e '...'`. Bucket's output is the evidence: run what
   you write and show the user the `spill` output instead of describing it.

## The model on one screen

```clojure
{:id "01K..." :name "order-7" :meta {} :value v :logs [...] :errors [...]}
;; failed  <=>  (seq :errors)       log entry message is under :value
```

- A **step** is a function `value -> bucket`. A **plain function** is
  `value -> value`. Bucket has three ways to use a plain function, and
  picking the right one is most of writing bucket code:

  | | `(b/stir-in b f)` | `(b/pass b (b/step f))` | `(b/pass b (wrap f))` |
  |---|---|---|---|
  | what `f` prints | goes to the terminal | becomes log lines | log lines, inside a trace |
  | an exception | becomes the error | becomes the error | becomes the error |
  | trace lines (`-->`, `args:`, `returning:`, `<--`) | none | none | yes |
  | use it for | pure helpers | legacy code in a pipeline | boundaries you want a record of |

  A function written for bucket (it returns a bucket) goes straight into
  `pass`; `(b/trace f)` adds the trace lines to it.
- Failures never escape as exceptions. Thrown exceptions (`:kind :thrown`),
  invalid data (`:kind :invalid`: `b/check` failures, exceptions marked
  `:bucket.error/invalid true`), steps that return a non-bucket and bad
  joins (`:kind :misuse`) all become `:errors`, next to what your code
  reports (`:kind :reported`). Misuse you could catch
  up front throws immediately: unknown options (with a "did you mean"),
  invalid strategies, non-bucket arguments.

| You have | Use | Gives |
|---|---|---|
| a value | `(b/grab v)`, `(b/grab nil :errors [...])` | a new bucket |
| a step | `(b/pass bucket step)` | same bucket, continued |
| a plain function | `(b/stir-in bucket f)` | same bucket, continued |
| several steps | `(b/brigade s1 s2 s3)` | one step |
| many inputs | `(b/gather-with step xs)` | new bucket of a vector, every error |
| many buckets | `(b/gather buckets)` | new bucket of a vector, every error |
| a rule the value must meet | `(b/check bucket valid? :message "...")`, any predicate (malli, spec, ...) | same bucket, or failed `:invalid` |
| a failure to handle | `(b/recover bucket (fn [errors] bucket'))`, `:recover-if error/reported?` to leave bugs failed | replaced, recorded |
| a plain fn, as a step | `(b/step f)` | printed lines as logs, exceptions as errors, no trace |
| a step you want traced | `(b/trace step)` | the same step, with `-->`/`<--` lines |
| a plain fn you want traced | `(wrap f args...)`, `(wrap f)` as a step | trace, captured stdout, errors |
| a whole legacy namespace | `(wrap-ns 'ns)` → `{:fn-name wrapped}` | steps; ns unchanged |
| legacy code to observe, unchanged | `(b/trace! 'ns)` + `(b/fill f args...)` | the nested call tree |
| a plain fn of N args, on buckets | `(b/bucketize f)` | lifted fn, no trace |
| the end of the line | `(spouts/spill b)` | prints, returns the value |
| one part | `spouts/drain-value`, `drain-errors`, `drain-logs` | plain data |

Aliases used throughout: `b` = `bucket`, `log` = `bucket.log`, `spouts` =
`bucket.spouts`, `wrap`/`wrap-ns` referred from `bucket.wrap`, `secret` =
`bucket.log.secret`, `error` = `bucket.error`, `record` = `bucket.record`.

What `(spouts/spill b)` prints by default (logs, errors, value), so you
know it when you see it. Here for `(b/pass (b/grab "abc") (wrap parse))`
where `parse` throws:

```
Sun Dec 20 15:58:56 2026 - INFO    :--> my.app/parse
Sun Dec 20 15:58:56 2026 - INFO    :    args: ["abc"]
Sun Dec 20 15:58:56 2026 - INFO    :<-- my.app/parse
error 1/1 (thrown): NumberFormatException: For input string: "abc"
  stacktrace:
java.lang.NumberFormatException: For input string: "abc"
 at java.lang.NumberFormatException.forInputString (NumberFormatException.java:67)
    ...                                       (5 frames, then "... N more frames")

=== Bucket Value ===
nil
```

Errors read `error <i>/<n> (<kind>): <message>`, with `from bucket: <id>`
under those that came from another bucket (`gather`). A skipped step reads
`WARNING :skipped pass my.app/charge: the bucket has 1 error`.

## The adoption lifecycle

### Phase 1: Discover — "how could I use buckets in this program?"

1. **Survey.** Run `scripts/survey.sh` on the repo. It points at files with
   try/catch, throws, printing, logging calls, I/O, loops and `-main`s.
   Then read those files. The counts only tell you where to look. Note who
   calls each candidate, how it fails today, what it prints or logs, whether
   it handles secrets, and whether it returns lazy seqs.
   `references/instrumenting.md` lists what each signal suggests.
2. **Try it before you claim it.** Run the program as it is today on real
   or sample input. Then, for the most promising spots, run a quick bucket
   version outside their source tree: an observe-only trace (`with-tracing`
   + `fill`) or a few lines of `wrap`/`gather-with` loaded with
   `clojure -Sdeps '...'`. Keep both outputs for the report. The user's own
   program, today and with bucket, convinces far more than a description.
3. **Report the opportunities** using the template in
   `references/planning.md`. Each opportunity names its file and function,
   what happens today, which bucket tool helps and how, how invasive it is
   and what it costs. Rank them by the pain they remove, say where bucket
   *wouldn't* help, and end by asking which ones to pursue.

The ways in, from least to most invasive, are covered in detail in
`instrumenting.md`:
- *observe* (`trace!` + `fill`): no code changes, a full call tree;
- *wrap the boundary* (`wrap`, `wrap-ns`, `(partial b/fill f)`): new code
  gets buckets, old callers are untouched;
- *facade*: new bucket-returning functions next to the old ones;
- *rewrite as steps*: the best logs and errors, but every caller changes.

### Phase 2: Plan

Turn the user's choices into an adoption plan (template in
`references/planning.md`): goal, scope, dependency change, small ordered
steps that each leave the program working and have a check, contract changes
with their callers, tests, monitoring and rollback. Put the least invasive
steps first. Questions only the user can answer go at the top as open
questions: which collector, where files go, whether a public API may
change. Ask whether to save the plan in the repo. Wait for their go-ahead
before changing code.

### Phase 3: Implement

Work through the plan one step at a time:
- **Capture the "before" first.** Run the program, or the part you'll
  change, on the inputs that matter, and save its output and exit status.
  Then show the comparison as soon as a step changes behaviour.
- Do what the plan says. If something it didn't foresee comes up (a caller
  you missed, a direct-linked build), stop and tell the user. Don't quietly
  widen the scope.
- **Write it in their style.** Use their namespace layout, aliases, test
  framework and formatting. Bucket's own repository has strict house rules
  (no `#()`, no macros); those are for contributors to bucket, not for the
  user's code. `references/patterns.md` has the recipes.
- When a function's contract changes (it now returns a bucket), grep for
  every caller and update them in the same step.
- **Verify each step by running it.** Evaluate the code, run their test
  suite, and report the test counts before and after.
- **Finish with the comparison.** In the chat, show the before and after
  outputs side by side, a short walk through the new code (which bucket
  call does what), where the logs now go (absolute paths), and the
  decisions left to the user. The file-by-file changes, the test list and
  the remaining notes go in the report.

### Phase 4: Use, test and monitor

The change isn't finished until the user can trust it and see it in
production. `references/operating.md` covers this:
- **Tests** for the value, the errors (every failure path, every bad input
  of a batch) and the key log lines; characterization tests from `fill`
  traces before refactoring legacy code.
- **Everyday use**: REPL recipes for inspecting buckets and debugging with
  `fill`.
- **Monitoring**: send logs and errors where the user already looks (JSON
  lines to stdout, ECS, OpenTelemetry logs and spans, or their logging
  library). Alert on failed buckets, error counts, skip warnings and job
  exit status. Check secrets and log volume before shipping.

## Writing bucket code

Read `references/patterns.md` for the recipes. The essentials:

- Steps log what they decided (`(-> (b/grab x) (log/info "..."))`) and fail
  with data: `(b/grab nil :errors [{:message "no price for kiwi" :sku sku}])`
  or an `ex-info`. `recover` and HTTP mappings can then branch on the error.
  Give `recover` a `:recover-if` (usually `error/reported?`) so a fallback for an
  expected failure doesn't also swallow exceptions and misuse.
- Keep plain functions plain and use `stir-in`. Not everything needs to be a
  step.
- Write chains with `->`: every function takes the bucket first and its
  options last (`wrap` and `fill` take an options *map first*, because they
  call a function with arguments).
- At the edge of the program, `spill` (scripts) or drain/convert (services,
  libraries). Don't let buckets leak into APIs whose callers expect plain
  values unless that's the point.

## Gotchas

These are the mistakes that waste the most time. Check them first when
something behaves strangely.

- **`pass` with a plain function** fails, as a `:misuse` error, *after*
  `f` already ran: "pass: my.ns/f returned java.lang.Long, not a bucket.
  A step must return a bucket: make a plain function a step with b/step
  or b/wrap". Use `(b/step f)` or `wrap`, `stir-in`, or make the function
  return `(b/grab ...)`. The reverse mistake, `(b/stir-in b (b/step f))`,
  doesn't fail: it leaves a bucket inside the bucket's value.
- **`grab` options come after the value.** `(b/grab nil :errors ["x"])`.
  `(b/grab :meta {:a 1})` throws, and `(b/grab :meta)` holds `:meta`.
- **`spill` prints to stdout only by default.** Files are opt-in:
  `:file [:logs :errors :value]` writes them (logs and errors as JSON
  lines, the value as EDN) into the working directory, or where `:path`
  says. `:stdout []` prints nothing.
- **`:error-exit 1` calls `System/exit`.** Use it only at the end of a script,
  never in a REPL or test. To stop at a failed step and keep the process,
  throw instead: `(spouts/spill b :throw-fn (spouts/throw-when :error))`
  prints, then throws an ex-info describing the errors (`:nil`,
  `:error-or-nil` for a nil value); by default spill never throws.
- **`wrap` takes its options map first**: `(wrap {:fn-name "add"} f x)`.
  `bucketize` takes keyword options after `f`.
- **wrap and fill take a recording function, not logging options.** By
  default they record every call whole; `{:record-fn (record/standard
  :return? false :limits {:max-items 5})}` records less. What is printed is
  chosen where it is printed, by a log function:
  `(spouts/spill b :log-fn (log/standard :limits {:max-items 5} :spacing 2))`.
  To print less, put a filter in front of it:
  `(log/pipeline (log/without :args :return) (log/standard))`.
- **`(wrap f)` with no arguments returns a function; it doesn't call `f`.**
  To call a zero-argument function now, write `((wrap f))`.
- **`fill` takes the function and its arguments**: `(b/fill f x)`, not
  `(b/fill (f x))` (that throws, because `f` already ran untraced). For a
  block of code use `(b/fill (fn [] ...))`.
- **`trace!` is global** and stays until `untrace!`. Prefer
  `(b/with-tracing targets (fn [] ...))`. It only sees calls through vars,
  so not direct-linked builds, inlined core fns, multimethods, protocols or
  macros.
- **Lazy results hide exceptions.** The bucket looks fine and the exception
  fires later in the consumer. Use `doall`/`vec`, or
  `(wrap {:record-fn (record/standard :limits {:realize :all})} f x)`.
- **Wrapped code goes quiet** because its printing is captured into the
  logs. Pass `{:capture-stdout? false}` to `wrap` or `fill`.
- **Secrets**: `secret/mark` a value, or flag its key
  (`secret/flag-keys! :password`, or bind `secret/*secret-keys*`), before
  it reaches a traced call. Values are redacted when recorded, so no log
  function can print them. Keys named like secrets (`:token`, `:api-key`,
  ...) and secret-looking text (URL passwords, `password=...`,
  `Bearer ...`) are redacted too, in recorded calls and in everything bucket
  prints or writes (key names stay: `{:password <redacted>}`), unless the
  name's last word describes the secret (`:credential-source`, `:token-count`). A function that *returns* a secret puts it plainly in
  `:value`, so mark it again.
- **`fill` doesn't unwrap marked secrets.** Traced code receives the
  `Secret` object itself, so a real HTTP client would send `<redacted>`.
  Only `wrap`/`step` with `:unwrap-secrets? true` unwrap them. Under `fill`, keep the function
  that consumes the secret untraced, or pass the secret in a map
  under a flagged key.
- **Batch errors name a bucket id, not your input.** `gather` tags each
  error with `from bucket: 01m9...`, even when the buckets have a `:name`.
  Put the row, file or id into the error itself; see "Tagging errors with
  their input" in `references/patterns.md`.
- **`spill` prints 5 frames of each exception's stack trace;**
  `:error-fn (error/standard :max-frames :all)` prints them all. For a
  terminal or a job's console, print a short summary of
  `(map :message (spouts/drain-errors b))` and send the details to files
  (`:stdout [] :file {:parts [...] :path (spouts/path :dir ...)}`; spill
  has no `:dir` of its own). See `patterns.md` section 6.
- **Traced entries are data, not text.** The `-->`, `args:`,
  `returning:` and `<--` entries carry `:kind` (`:enter :args :output
  :return :exit`), `:fn` and the raw `:value` (nil on `-->`/`<--`); the
  text is made only when printed. In tests and code, match on
  `(filter (fn [e] (= :enter (:kind e))) logs)` and `:fn`, not on
  `"-->"` strings. `log/filter :value [:eq #"..."]` assumes text and can
  throw on a traced bucket; to filter printed lines, put
  `(log/only :value [:eq #"..."])` after `log/render` in a `:log-fn`.
- **`:bucket/show-return` is read from the function you hand over.**
  `(defn ^{:bucket/show-return count} rows [...] ...)` puts it on the var,
  so it works with `wrap-ns`, `fill` (traced vars) and `(wrap #'rows x)`,
  but not `(wrap rows x)`, which gets the bare function.
- **`log/error` doesn't fail the bucket.** It's a log line at level error.
  To fail, use `b/fail` or `:errors`.
- **Comparing buckets** in tests fails on `:id` and timestamps. Compare
  values, error `:message`s and log `:value`s.
- **In babashka, anonymous and local functions are named `fn`** in trace
  lines (`--> fn`), skip warnings and `check` failures: babashka interprets
  them, so there is no compiled class to name them from. Functions defined
  with `defn` keep their `ns/name`. Use `defn` steps, or pass `:fn-name` to
  `wrap`/`bucketize`, when the names matter.
- **Skip warnings** in logs (`skipped pass ns/f: the bucket has 1 error`)
  are expected after a failure, and always recorded. Leave them out of
  what is printed with `:log-fn (log/pipeline (log/without :skip) (log/standard))`.

## When bucket isn't the right tool

Say so when it isn't. Hot inner loops (microseconds of overhead per call),
code whose callers rely on exceptions and which nobody needs to observe, and
simple pure helpers gain little. For a lookup whose callers just want "value
or reason", an Either via `monad.instrument/instrument-ns` may fit better
(`references/instrumenting.md`, section 5).
