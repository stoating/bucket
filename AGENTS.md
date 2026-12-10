# AGENTS.md

Notes for AI agents (and humans) working on this repository.

## What this is

Bucket is a Clojure library: a beginner-friendly monad that carries a value
together with logs, errors and metadata. The public vocabulary avoids monad
jargon: `grab` (pure), `pass` (bind), `stir-in` (fmap), `consolidate` (join),
`gather` (sequence), `gather-with` (map-m), `bucketize` (lift), `recover`
(catchError), `pass->` (Kleisli composition), and `spill` / `pour-into` /
`drain-*` for getting things out.

A Bucket is a plain map:

```clojure
{:id "<ulid>" :name "..." :meta {} :value v :logs [entry ...] :errors [entry ...]}
```

`:name` is only present when given. A bucket has failed when `:errors` is
non-empty.

## Layout

```
src/
  monad.clj             plain monad: Monad protocol (pure, bind) + derived ops; knows nothing about buckets
  bucket.clj            public API (grab, pass, stir-in, gather, bucketize, recover, print, tracing)
  util/                 option validation (opts), formatting (format), stdout/file output modes (output), time, defaults
  schemas/              malli schemas, as plain data (malli itself is not a dependency)
  bucket/               every top-level file is the front door to the directory of the same name
    core/
      type.clj          the Bucket type: make, fail, failure, bucket?, failed?, catchable?, try-catching, attempt, tag
      step.clj          running steps: absorb, call-step, skip, proceed?, collect, grab-args, combine-args, invoke, *log-skips?*
      monad.clj         Bucket's Monad instance (`instance`, `monad-with`) + the extended ops bucket.clj calls
      strategy.clj      :meta / :logs / :errors combining strategies
    error.clj  error/   error entries, printing, handle
    log.clj    log/     log entries, filters, size limits, printing, secrets
    meta.clj   meta/    meta printing
    spouts.clj spouts/  spill, pour-into, drain-*; reserve (serialize, summarize), pour, print
    wrap.clj   wrap/    wrap, trace (instrument!/traced), wrapper/ (the composable wrapper steps)
test/                   mirrors src; test/bucket/api/ holds the tests of bucket.clj's functions
examples/               runnable reports; each .clj regenerates the .md next to it
```

Rules for the layout:
- No loose files under `src/bucket/`: a `foo.clj` there is the public front
  door to `foo/`. New internals go into the directory they belong to.
- Public namespaces people `require` are `bucket`, `bucket.log`,
  `bucket.error`, `bucket.meta`, `bucket.spouts`, `bucket.wrap`,
  `bucket.log.secret`, `bucket.spouts.reserve`. Don't rename them casually.
- Tests mirror the source path (`src/bucket/core/type.clj` ->
  `test/bucket/core/type_test.clj`, ns `bucket.core.type-test`).

## The monad layering

- `src/monad.clj` stays vanilla: the `Monad` protocol plus `fmap`, `join`,
  `>=>`, `sequence-m`, `map-m`, `lift` derived only from `pure`/`bind`. Every
  op takes the instance first, `(monad/bind m mv f)`, because buckets are plain
  maps and can't be dispatched on. Don't add bucket concerns here.
- `bucket.core.monad/instance` is the bare Bucket monad (no skip logs, meta
  `:merge`); it satisfies the monad laws exactly (`test/monad_test.clj`
  checks them, comparing buckets without `:id`).
- `bucket.core.monad/monad-with` builds an instance configured from options
  (`:meta-strategy`, `:on-failure`, `:op`, `:log-skip?`). The extended
  `bind`, `fmap`, `join` and `>>` validate options and then call the generic
  op with such an instance.
- `sequence-m`, `map-m`, `lift` and `recover` are deliberately bucket-specific:
  they look at every input and collect all errors (tagging entries with
  `:bucket`, the id they came from), where the generic versions stop at the
  first failure.
- `bucket.clj` is a thin, documented facade over `bucket.core.monad`.

## Behavioural contracts to preserve

- Failures never escape as exceptions at runtime: exceptions in steps, steps
  returning a non-bucket, joining a non-bucket all become `:errors`. Only
  what `bucket.core.type/catchable?` rejects (VirtualMachineError except
  StackOverflowError, LinkageError) is rethrown; interrupts re-set the
  thread's interrupt flag. Use `type/try-catching`, never a bare
  `(catch Throwable ...)`. To branch on whether something threw, use
  `(let [[v failure] (type/attempt ...)] (if failure ...))` rather than a
  sentinel map like `{::failed t}`.
- Misuse detectable up front throws immediately: unknown options (via
  `util.opts/check!`, which suggests "did you mean ...?"), invalid
  strategies, non-bucket arguments. Validate options of every public function.
- Skipped steps on a failed bucket log a `:warning` unless `:log-skip?` is
  false or `bucket.core.step/*log-skips?*` is bound to false. The message
  names the operation and the function (`util.format/fn-name`), and tests
  assert on it, including the test namespace name.
- Secrets: marked values (`bucket.log.secret/mark`) and flagged keys must
  never reach logs, printed output, serialization or error entries.
  Anything printed goes through `secret/redact` and `limit/printable` or
  `limit/render`.
- `bucket.wrap.trace/tracer-namespaces` matches the library's own top-level
  namespace prefixes (`bucket|monad|util|schemas`) so they can't be
  instrumented. Update it when adding or renaming a top-level namespace.

## Code style

- Write pipelines with `->` and `->>`, not nested inside-out calls:
  `(->> xs (map f) (filter p) vec)`, `(-> x class .getName)`. When the
  threaded value would land in the middle of an argument list, use a `let`
  binding instead of `(#(f a % b))` or `as->`. Leave conditionals and
  single calls as they are.
- Don't use the `#(...)` anonymous function shorthand anywhere (source,
  tests, examples, docstrings). Write `(fn [entry] ...)` with a meaningful
  parameter name; avoid shadowing an outer binding.
- Inline `fn` or named helper:
  - keep an inline `fn` when its body is one short expression, it is used
    once, and especially when it closes over locals;
  - extract a named, docstringed helper when the body has its own branching
    (`cond`, a real `if`) or spans more than a line or two, when the same
    logic appears twice, when a name would explain *why*, or when it is worth
    testing on its own. Give each extracted helper a test.
  - order a helper's arguments so the captured value comes first; then call
    sites can use `(partial helper captured)` instead of a lambda, e.g.
    `(some (partial contains-word? lower-input) words)`.
  - name conditions too: a `cond` whose tests are named predicates
    (`too-deep?`, `keep-unrealized?`) and whose branches each call one
    helper reads as a table of cases. See `bucket.log.limit/limit` and
    `bucket.log.secret/reveal-walk`.
  - when logic is copied across namespaces, move it to one place
    (`util.output` for the :out modes, `compares?` in the log filters).
  - private helpers are tested through their var: `(@#'ns/helper ...)`.
  - examples: `bucket.log.secret/hide-secret`, `contains-word?`,
    `matches-ignoring-case?`, `bucket.core.step/skip-message`. The `:check`
    fns in `examples/` stay inline: each is a short one-off tied to its case.
- Namespace aliases: `type` for `bucket.core.type`, `step` for
  `bucket.core.step`, `m` for `monad` inside `bucket.core.monad`, `monad`
  for `bucket.core.monad` in `bucket.clj` and its tests.
- Docstrings state behaviour, options with defaults, and a malli schema
  block for public functions (`{:malli/schema ...}` metadata too).
- Keep docs in step with code: README (including its repository tree),
  namespace docstrings, and the examples.

## Working on it

The machine runs NixOS; tools not on PATH can be run with comma: `, rg ...`.

- Run all tests: `clojure -M:test` (cognitect test-runner over `test/`).
  Record the test/assertion counts before and after a change.
- REPL: `clojure -M:nrepl` starts nREPL with CIDER middleware (writes
  `.nrepl-port`); clojure-mcp (`:mcp` alias) connects through it. After moving
  or renaming namespaces, the running REPL still holds the old ones: restart
  it or `(clojure.tools.namespace.repl/refresh)` (tools.namespace is only on
  the classpath with the `:dev` and `:nrepl` aliases).
- Dependencies: keep `:deps` to what `src` loads at runtime (clj-ulid,
  jsonista, clojure). Dev-only tools go in aliases.
- Examples are not part of the test suite: run `clojure -M examples/usecases.clj`
  and `clojure -M examples/wrapping.clj` after changing behaviour or
  namespaces. Each regenerates its `.md`; a run should end with "0 flagged".
  Regenerating changes every random bucket id in the `.md`, so keep the old
  file when nothing but ids changed. The runs may create output directories
  (`out/`, `logs/`, ...) in the repo root; check what they contain before
  deleting them.
- Moving namespaces: use `git mv`, then update every reference (`src`,
  `test`, `examples`, README, docstrings, fully qualified symbols like
  `bucket.core.step/*log-skips?*`), and also strings that embed namespace
  names (expected skip/trace messages in tests, `tracer-namespaces`).
