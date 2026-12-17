# Opportunities report and adoption plan

Templates for phases 1 and 2. The point of both documents is that the user
can make decisions from them: every item names a real place in their code,
says what changes, and says what it costs. Leave out generic praise of
bucket.

## Phase 1: "How could I use buckets in this program?"

Answer with an opportunities report, after you've run the survey and read the
code (see `instrumenting.md`). Rank the opportunities by value to the user:
pain they already have (bugs that are hard to diagnose, batch jobs that die
on the first bad row, silent failures) beats tidiness.

````markdown
# Where bucket could help in <project>

<Two or three sentences: what the program does, how it handles failure and
logging today, and the one or two places bucket would help most.>

## Opportunities

### 1. <Short name, e.g. "Nightly import stops at the first bad row">
- **Where:** `src/app/import.clj:42` `import-all` (called from `-main`)
- **Today:** <one sentence>, and the real output:
  ```
  import failed: For input string: "abc"
  ```
- **With bucket:** <tool and effect, one sentence>, and the real output of
  the prototype you ran on the same input:
  ```
  4 of 7 rows imported, 3 failed
    FAILED row 3: For input string: "abc"
    FAILED row 5: rejected by mail api
  ```
- **How:** the few lines that do it, each key call commented:
  ```clojure
  (-> (b/gather-with import-row rows)      ; every row runs; every error is kept
      (spouts/spill :stdout [] :error-exit 1)) ; details to files, exit 1 on failure
  ```
- **Change:** <level: observe / wrap boundary / facade / rewrite as steps;
  which functions and callers change>
- **Cost:** <contract change? callers to update? overhead? new dependency>

### 2. ...

## Where bucket wouldn't help
<Hot loops, pure helpers, code whose callers rely on exceptions: say why,
briefly.>

## Suggested first step
<The smallest change that shows value, usually an observe-only `fill` trace
of the worst area, or one wrapped boundary.>
````

Keep it to the 3 to 6 opportunities that matter, and end by asking which ones
the user wants to pursue. The before/after outputs are what make the report
convincing, so never leave them out. Keep the prose around them short. The
chat reply that goes with the report is a conversational summary: the top
one or two opportunities with their before/after, then a link to the file.
Don't paste the whole report.

## Phase 2: the adoption plan

Once the user has chosen, write the plan. Ask whether they want it saved in
the repo (for example `docs/bucket-adoption.md`) or only in the conversation.

```markdown
# Bucket adoption plan: <project>

## Goal
<What the user wants to get out of it, in their words: "see why invoices are
wrong", "a nightly job that reports every bad row", "traces in Grafana">

## Scope
- In: <namespaces / functions, with the level for each>
- Out: <what stays as it is, and why>

## Dependency
<deps.edn change: main deps or a :dev alias; pinned sha>

## Steps
Each step is small, leaves the program working, and has a check.

1. **Add the dependency** (<alias>). Check: `(require 'bucket)` loads.
2. **Observe <area>** with `with-tracing` + `fill` in `dev/<ns>.clj`.
   Check: the trace shows <the call we care about>.
3. **Wrap <boundary fn>** as a step. Check: <test name> passes; failure case
   gives error "<message>".
4. **Rewrite <fn> as a step / add a facade**. Callers to update:
   <list from grep>. Check: <tests>.
5. **Spill / export at <entry point>** with <options>. Check: <file appears /
   JSON lines reach the collector>.

## Contract changes
| Function | Before | After | Callers |
|---|---|---|---|

## Tests
<New tests per step: success value, failure errors, key log lines; a
characterization test from a fill trace where code is refactored.>

## Monitoring
<Where logs and errors go (stdout JSON lines, ECS files, OTLP traces), what
counts as an alert (failed bucket, error count, exit status), and the
secrets to mark or flag before anything is shipped.>

## Rollback
<How to undo: remove the alias, `untrace!`, revert the facade. Steps 1 to 3
change no existing contracts.>
```

Order the steps so the least invasive ones come first and each step ships on
its own. If something in the plan depends on a decision you can't make
(which collector, file locations, whether to change a public API), list it
as an open question at the top instead of guessing.
