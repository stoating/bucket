# AGENTS.md

Notes for AI agents (and humans) working on this repository.

## What this is

Bucket is a Clojure library: a beginner-friendly monad that carries a value
together with logs, errors and metadata. The public vocabulary avoids monad
jargon: `grab` (pure), `pass` (bind), `stir-in` (fmap), `consolidate` (join),
`gather` (sequence), `gather-with` (map-m), `bucketize` (lift), `recover`
(catchError), `brigade` (Kleisli composition), `check` (fail when a
predicate rejects the value), and `spill` / `pour-in` / `drain-*` for
getting things out.

A Bucket is a plain map:

```clojure
{:id "<ulid>" :name "..." :meta {} :value v :logs [entry ...] :errors [entry ...]}
```

`:name` is only present when given. A bucket has failed when `:errors` is
non-empty.

## Layout

```
src/
  monad.clj             the plain monad, apart from bucket: Monad protocol (pure, bind) + derived ops; knows nothing about buckets
  monad/                its optional extras, still knowing nothing about buckets: error.clj (MonadError, attempt, attempting), writer.clj (MonadWriter), instrument.clj (instrument, traced, instrument-ns)
  bucket.clj            public API (grab, pass, stir-in, consolidate, gather, gather-with, bucketize, brigade, recover, check, step, trace, print, trace!, untrace!, fill, with-tracing)
  bucket/               every top-level file is the front door to the directory of the same name; read top down: a front door's docstring ends with a reading guide, each file one level down
    monad.clj  monad/   Bucket's Monad instance (`instance`, `monad-with`) + the extended ops bucket.clj calls; below it run (continue-with, call-step, skip, proceed?), combine (combine, grab-args, combine-args, invoke), recover, check, grab (pure's options)
    types.clj           the types, as malli schemas in plain data: Bucket, LogEntry, ErrorEntry, Step, the option maps, ...; keyword-options, bucket-of. Public, so tools built on bucket use them in their own schemas
    opts.clj            keyword options, checked (keyword-args, check!, check-choice!, check-fn!, check-booleans!): public, so tools built on bucket read options the same way
    util/               formatting (format), stdout/file output modes, print-part! and writing files, capturing printed lines (output), functions of entry vectors: pipeline, each, without (entries), JSON text (json), a namespace's functions (vars)
    core/
      type.clj          the Bucket type: make, fail, failure, bucket?, failed?, catchable?, attempt, attempt-fn (:throw-if), tag
      options.clj       checking options and inputs: check-options! (one table of option checks), check-fail-fast!, check-buckets!, check-steps!
      strategy.clj      :meta / :logs / :errors combining strategies
    error.clj  error/   error entries, printing, handle; shape (error functions: standard and its parts)
    export.clj export/  logs/errors/traces in standard formats: record (neutral records), span (call tree from :call markers), json-lines, ecs, otel/ (logs, traces, over encoding: what both share)
    log.clj    log/     log entries, filters, combining several buckets' logs (combine: log/combine, log/chronological), size limits, printing, secrets; shape.clj (log functions: standard) over shape/parts (the parts it is built from) over line (one entry's text); limit.clj over limit/cut (cutting each kind of value) and limit/kept (the copy a log entry keeps); secret.clj over secret/ likely, hide, reveal, marked
    meta.clj            meta printing
    record.clj record/  recording functions: standard (what wrap and fill record of args, output, returns)
    spouts.clj spouts/  spill, path, throw-when, pour-in, drain-*; destination (spill's options), path (the standard path function), throwing (the standard throw function, what it throws), emit (writing the parts), render (a part's text), pour-in (merging buckets), pour, print; extra (summarize, ...) and serialize
    wrap.clj   wrap/    step (a plain function as a step: attempting, printed lines as logs, marked args unwrapped), trace (a step's calls recorded: instrument/traced), wrap (bucketize ∘ trace ∘ step), wrap-ns, trace!, untrace!, with-tracing, fill; below it arguments (checking them), call (step's and trace's monads), trace (swapping vars), collect (fill's trace; below it collect/record, recording into the trace, collect/stream, streaming it, and collect/returned, a call that returned a bucket), recorder (traced's options), entries (the data entries of a call), returning (what its returning: entry holds), snapshot (values copied, frozen, secrets redacted), capture (printed lines)
test/                   mirrors src, one test file per namespace (bucket.clj's in bucket_test.clj); schema_check.clj checks every call against its type while the tests run
docs/                   one page per public function (setup.clj: the shared example code; check.clj runs every page)
bb/                     babashka scripts for developers; bb.edn runs them
  src/                  agent_config (connect agents to clojure-mcp), lib_tests (the test suite under babashka), types_sync (what is made from the types: their docstrings, clj-kondo config)
  test/                 their tests (bb test:bb)
resources/              clj-kondo.exports/: the type config bb types:sync writes (shipped in the jar)
build.clj               the jar and the Clojars deploy (`clojure -T:build jar|deploy`; the release flow runs the deploy)
release-notes/          <version>.md: each GitHub release's text, written before releasing
.github/workflows/      test.yml (CI: flow-bucket's checks flow), sync-skill.yml (mirrors plugin/), release.yml (by hand: flow-bucket's release flow)
.github/flow/           the flows' starting contexts: checks.edn (the checks CI runs), sync-skill.edn (what the skill mirror copies), release.edn (where the version is written)
plugin/                 the `bucket` agent skill for library users (Claude Code, Copilot, Codex, Gemini); mirrored to stoating/clojure-bucket-skill by .github/workflows/sync-skill.yml, as .github/flow/sync-skill.edn says (evals/ stays here)
```

Rules for the layout:
- No loose files under `src/bucket/`: a `foo.clj` there is the public front
  door to `foo/`. New internals go into the directory they belong to.
- Files are grouped by level, read top down: a front door holds the public
  functions and says, at the end of its docstring, which files to read
  next; each of those holds the helpers one level down (and may itself be
  the front door to a deeper directory, like `log/limit.clj` over
  `log/limit/cut.clj`). Don't put high- and low-level functions side by
  side in one file: a new helper goes into the file of its level.
- Public namespaces people `require` are `bucket`, `bucket.log`,
  `bucket.error`, `bucket.meta`, `bucket.spouts`, `bucket.wrap`,
  `bucket.export`, `bucket.record`, `bucket.log.secret`, `bucket.log.limit`,
  `bucket.spouts.extra`, `bucket.opts`, and the monad layer: `monad`,
  `monad.error`, `monad.writer`, `monad.instrument` and
  `bucket.monad` (its `instance`). Don't rename them casually.
- Tests mirror the source path (`src/bucket/core/type.clj` ->
  `test/bucket/core/type_test.clj`, ns `bucket.core.type-test`): exactly
  one test file per namespace, and no test file without one (the helpers
  `schema_check`, `test_helpers` and `monad/instances` aside). JVM-only
  tests of the same namespace go in its `_jvm_test.clj`.

## The monad layering

- `src/monad.clj` stays vanilla: the `Monad` protocol plus `fmap`, `join`,
  `>=>`, `arr`, `sequence-m`, `map-m`, `lift` derived only from `pure`/`bind`. Every
  op takes the instance first, `(monad/bind m mv f)`, because buckets are plain
  maps and can't be dispatched on. Don't add bucket concerns here.
  Keep it short and approachable: anything beyond Monad and its derived ops
  goes under `src/monad/`.
- `src/monad/` holds the optional protocols, each in its own file:
  `monad.error/MonadError` (`throw-error`, `catch-error`) and
  `monad.writer/MonadWriter` (`tell`); and `monad.instrument`, the functions
  built on them: `instrument` (a plain function returning monadic values;
  exceptions become failures when the instance can fail), `traced`
  (instrument plus one `tell` per event of the call: `[:enter name]`,
  `[:args args]`, `[:output line]`, `[:return value]`, `[:exit name]`) and
  `instrument-ns`. Their tests (`test/monad/`) use the small Either, Writer
  and Logged monads in `test/monad/instances.clj`.
- `bucket.wrap/wrap` is `instrument/traced` on a Bucket monad: the bucket-specific
  parts (nesting depth, secrets, limits, unmarking arguments, binding
  `*depth*`/`*caller*`) are traced's `:entry` and `:around` options, made in
  `bucket.wrap.recorder`. Change what wrap logs there, not in `traced`.
- wrap and fill record a call with the same builders in
  `bucket.wrap.entries`: `layout` (where the entries go), `inside` (the
  call's body, bindings for nested calls), `enter-entry`, `exit-entry`,
  `raw-entry` + `recorded`, and in `bucket.wrap.returning` `return-raw` +
  `return-data`, `hand-up!`. fill
  adds only its policy: a value that throws while it is recorded becomes
  `:unloggable` (`or-unloggable`) so traced code is never changed. A new
  entry or field goes in the builders, for both.
- `bucket.monad/instance` is the bare Bucket monad (no skip logs, meta
  `:merge`); it satisfies the monad laws exactly (`test/monad_test.clj`
  checks them, comparing buckets without `:id`).
- `bucket.monad/monad-with` builds an instance configured from options
  over the bare instance's defaults (`:meta-strategy`, `:on-failure`, `:op`,
  `:warn-on-skip?`, `:catch?`,
  `:log-recovery?`). The instance also implements `monad.error/MonadError`
  (catch-error is `recover`) and `monad.writer/MonadWriter` (tell makes a
  bucket with one entry). The extended
  `bind`, `fmap`, `join` and `>>` validate options and then call the generic
  op with such an instance.
- `sequence-m`, `map-m`, `lift` and `recover` are deliberately bucket-specific:
  they look at every input and collect all errors (tagging entries with
  `:bucket`, the id they came from), where the generic versions stop at the
  first failure. `:fail-fast? true` (on `gather`, `gather-with`,
  `bucketize`) is the escape hatch: it runs the generic `monad/sequence-m`,
  `map-m` or `lift` on the bare instance, so the result is exactly the plain
  monad's. Keep it that way: options that only make sense when every input
  is looked at are rejected with it (`options/check-fail-fast!`).
- `bucket.clj` is a thin, documented facade over `bucket.monad`.

## Behavioural contracts to preserve

- Failures never escape as exceptions at runtime: exceptions in steps, steps
  returning a non-bucket, joining a non-bucket all become `:errors`. Only
  what `bucket.core.type/catchable?` rejects (VirtualMachineError except
  StackOverflowError, LinkageError) is rethrown; interrupts re-set the
  thread's interrupt flag. Use `type/attempt` (or `type/attempt-fn` for a
  :throw-if option), never a bare `(catch Throwable ...)`.
- Every error entry has a `:kind` (`bucket.error.entry`): `:reported` for
  whatever the user passes (exceptions included), `:thrown` only where
  bucket catches an exception, `:invalid` for a value that failed
  validation (`check`, or a caught exception marked
  `:bucket.error/invalid true`, see `error-entry/marked-invalid?`), `:misuse`
  for bucket's own "called wrongly" errors. A new catch site records what
  it caught with `type/caught-failure` / `type/fail-caught` (or
  `error-entry/caught`, which picks `:thrown` or `:invalid`), and a new
  misuse error is made with `error-entry/misuse`, so `recover`'s `:when`
  (and `error/reported?` etc.) can tell them apart.
- Bucket depends on and recognises no validation library at runtime: its
  types are malli schemas written as plain data (bucket.types), and malli
  is only a test dependency. `check` takes
  any predicate (a library's validator included), and the only exceptions
  recorded as `:invalid` are those marked `:bucket.error/invalid true`.
  Don't add recognition of malli, spec or other libraries' exceptions:
  instrumentation failures are usually a caller's bug, and recording them
  as `:invalid` would let `recover :when error/invalid?` hide them.
- Misuse detectable up front throws immediately: unknown options (via
  `bucket.opts/check!`, which suggests "did you mean ...?"), invalid
  strategies, non-bucket arguments. Validate options of every public function,
  with bucket.opts' checks (`check-fn!` for a function option,
  `check-booleans!` for switches) rather than a new `ex-info` of the same
  kind; a message shows a value through `opts/shown-value`.
- Public functions take keyword options as `& args` and read them with
  `(bucket.opts/keyword-args "fn-name" args)`, not `& {:keys ...}`
  destructuring: options that don't pair up then throw a clear message
  instead of Clojure's "Don't know how to create ISeq from ...". The message
  shows keywords but never values (they may be secrets).
- Skipped steps on a failed bucket log a `:warning` entry of `:kind :skip`
  in every bucket operation (`pass`, `stir-in`, `consolidate`, `brigade`
  set `:warn-on-skip? true`); the bare instance, the `:fail-fast?` monad and
  wrap's internal ones don't, for the monad laws. A log function may leave
  them out of what is printed. The
  message names the operation and the function (`bucket.util.format/fn-name`),
  and tests assert on it, including the test namespace name.
- Logging has two stages, each a function with a standard default.
  Recording (wrap, fill, skips): entries are data (`:kind`, `:fn`, the
  values). `-->`, `<--` and skips are always recorded; the `:args`,
  `:output` and `:return` entries go through a recording function
  (`:record-fn` of wrap and fill, default `bucket.record/standard`), then
  `bucket.wrap.entries/recorded`, which keeps the raw entry's `:kind`,
  `:fn` and `:depth` and puts the value through `snapshot/snapshot`: a
  copy within the `:limits` the recording function set (`:realize` from
  them, else `*limits*`), mutable values frozen (`#atom {...}`), secrets
  redacted (marked, flagged, revealed, and likely ones:
  `secret/redact-likely`). Redaction always comes after the recording
  function. Printing is a log function, entries in, entries out
  (`bucket.log.shape`): spill and log/print take one as `:log-fn`,
  default `log/standard`. Choices about what is recorded go in the
  recording function, about what is shown in a log function or its
  parts, never in a new option of wrap or fill. fill's `:stream-fn`
  chooses neither: it is when entries are handed on (each entry of the
  new bucket once, as soon as it is final, known by identity; see
  `bucket.wrap.collect.stream/streamer`), not what is recorded or shown.
- Errors have no recording function: they are the result (a bucket failed
  when `:errors` isn't empty), and exceptions stay whole for callers. What
  is printed of them is an error function, entries in, entries out
  (`bucket.error.shape`), spill's and error/handle's `:error-fn`, default
  `error/standard` (5 frames). `error.shape/shown` hides the strings the
  errors hid and redacts likely secrets in messages after it runs, so no
  error function can print one.
- spill has two destinations, `:stdout` and `:file`, each a map of
  `:parts` and `:format` (`:file` also `:path`, a path function, default
  `spouts/path`) or just the vector of parts. The parts are the bucket's
  keys (any key, so a new key needs no option) plus `:bucket` and
  `:traces`, printed in a fixed order. spill renders each part to text
  itself (`bucket.spouts.render`) and writes it; it doesn't call the
  print functions (log/print, error/handle, b/print, meta/print), which
  keep their own `:out` and file options. They, `export/print-traces` and
  `extra/serialize-bucket` all print through
  `bucket.util.output/print-part!`: each gives only its text and how its file is
  named (a naming map; log/print's and error/handle's are `print/naming`). A choice about files goes in the
  path function, never in a new spill option; don't add a per-part one.
- Secrets: marked values (`bucket.log.secret/mark`) and flagged keys must
  never reach logs, printed output, serialization or error entries.
  Recorded values are redacted when recorded (`snapshot/snapshot`), so no
  log function can show them; anything else printed goes through
  `secret/redact` and `limit/printable` or `limit/render`.
- The `-->` and `<--` entries of wrap and fill carry a `:call` marker
  (`bucket.log.entry/call-marker`); `bucket.export.span` rebuilds the call
  tree from those, never from the text of the messages. Keep them on any
  new kind of traced call.
- What a `returning:` entry holds is decided in one place,
  `bucket.wrap.returning/return-data` (with `view-of` and `noted-passed?`),
  for both wrap and fill: a function's view (`:bucket/show-return`
  metadata) else the value, and `:passed?`; the passing note is the log
  function's (`log/note-passed`). A view that throws only changes the
  entry (`:unloggable`, printed `<could not be logged: ...>`); a snapshot
  that throws still fails a wrapped call, as `:realize` promises.
- `bucket.wrap.trace/tracer-namespaces` matches the library's own top-level
  namespaces (everything under `bucket` and `monad`) so they can't be
  traced. Keep every namespace of the library under one of the two. It is
  read when bucket.wrap.trace loads: bucket.clj requires the rest of the
  library before bucket.wrap, and bucket.wrap requires bucket.wrap.trace last.
- Bucket loads and runs in babashka, as a plain dependency. `src` uses
  only what babashka has: no library built on compiled Java classes
  (cheshire, not jsonista; JSON goes through `bucket.util.json`), and no Java class
  babashka leaves out (name it as a string instead, like
  `type/interrupt?` does). Functions babashka interprets have no class
  name, so `bucket.util.format/fn-name` names them after their var. `bb test:lib`
  checks all of this.

## Code style

The maintainer's priority is code that reads easily top to bottom, for
someone who doesn't already know it. When in doubt, choose the plainer
construct, even if it is a few lines longer.

### Readability

- A function should read as a short list of named steps or cases. When a
  `cond`/`if` grows, name its conditions (`too-deep?`, `keep-unrealized?`,
  `namespace-target?`) and move each branch's work into a helper, so the
  `cond` reads like a table:
  ```clojure
  (cond
    (string? x)              (limit-string x limits)
    (not (collection? x))    x
    (too-deep? depth limits) depth-marker
    ...)
  ```
  See `bucket.log.limit/limit`, `bucket.log.secret.reveal/reveal-walk`,
  `bucket.wrap.collect/traced-call`.
- Long bodies of public functions (option checks, message building, the
  inside of a `reduce`) go into named helpers: `check-wrap-opts!`,
  `unknown-options-message`, `next-row`.
- Give magic expressions a name that says what they mean:
  `(map-marker-entry more)` rather than `['... (-> more str (subs 3) symbol)]`;
  `likely-typo?` rather than a bare `(<= d (max 2 ...))`.
- Name locals for what they hold (`insertion`, `deletion`, `scrubbed`,
  `rendered-args`), not `v'`, `r`, `sq`.
- No sentinel values to signal failure (`{::failed t}` then `(map? x)`):
  return a pair, `(let [[v failure] (type/attempt (fn [] ...))] ...)`.
- Logic that appears in several places lives in one place: `bucket.util.output`
  (the :out modes and option checks of the print functions, `print-part!`,
  which they all print through, `show!` and `write-text!`, which spill
  uses too), `bucket.util.entries` (pipeline, each, without: the log and error
  functions are built from them; `of` and `with`, a sink's entries),
  `bucket.core.strategy` (`combine`, `combine-buckets`: what gather and
  pour-in share), `bucket.log.limit` (`per-kind?`, `check-per-kind!`,
  `for-kind`: limits per kind of entry), `compares?` (the log filters),
  `with-marker`. Logs and errors are handled alike: a function doing the
  same to both takes the key (:logs or :errors) as an argument rather than
  being written twice. Config files (deps.edn) are the exception: repeating
  entries there is fine, so don't build aliases-of-aliases to dedupe them.

### Types

- Every function, private ones included, carries its type as
  `{:malli/schema [:=> [:cat args...] ret]}` after its docstring, built
  from bucket.types (referred by name: `[:=> [:cat Bucket Step
  (keyword-options PassOptions)] Bucket]`). A type used by more than one
  function, or one a user would name, goes in bucket.types; keyword options
  are written as an options map type and given through `keyword-options`
  (which, like `bucket.opts/keyword-args`, also takes the map alone).
- Types are plain data: bucket.types requires nothing, and no source file
  requires malli.
- The schemas are the one source; what is made from them is written by
  `bb types:sync` (bb/src/types_sync.clj) and checked by `bb types:check`
  (CI fails when it is stale). After changing a schema or adding a typed
  function, run `bb types:sync`. It writes:
  - the end of every type's docstring in bucket.types, from a `Type:`
    line on: its schema as written, then every type it uses, all the way
    down, with theirs, so hovering over a type's name (in a function's
    schema, say) shows the whole type. Write only the text above `Type:`:
    what the type is, key by key or choice by choice. Functions get no such
    part: their `{:malli/schema}` already says it.
  - `resources/clj-kondo.exports/io.github.stoating/bucket/config.edn`:
    the function types as clj-kondo type config, so clj-kondo (lint, and
    editors through clojure-lsp) flags a call that breaks one. A varargs
    function's keyword options are beyond what clj-kondo can express:
    it checks the fixed arguments, and the instrumented tests the rest. bucket's
    `.clj-kondo/config.edn` reads it; it ships in the jar, so projects
    using bucket get the same warnings.
- The tests check them: `test/schema_check.clj` instruments every typed
  function before the suites run (`clojure -M:test`, `bb test:lib`), and a
  call that breaks a type fails the test that made it. A test that misuses
  bucket on purpose, to see bucket's own error, wraps that call in
  `(misusing (fn [] ...))`, which turns clj-kondo's type checks off
  there too (`.clj-kondo/config.edn`). Widen a type only when bucket really accepts
  the value (as `:time` takes an Instant); otherwise fix the test's data, or
  mark the misuse.
- A schema must never realize a lazy value: type a sequence that may be
  infinite as `seqable?`, not `[:sequential ...]`.

### Clojure idioms

- No macros. A function taking a thunk does the same job and is easier to
  read, test and compose: `(type/attempt (fn [] ...))`, `(secret/with-revealed values (fn [] ...))`,
  `(bucket/with-tracing vars (fn [] ...))`. Functions that take a thunk check it
  up front (`fn?`) so passing code by mistake throws a clear error. Where the
  work is usually one call, take the function and its arguments instead,
  like `apply`: `(bucket/fill f x y)` (a thunk is then the zero-argument case). The only
  macro left is the `a-macro` fixture in the trace tests, which exists to
  check that macros are skipped. Ask before adding one.
- Argument order follows clojure.core, so every function threads:
  - a function that acts on one bucket or log sink takes it first, with
    options (keyword args) last, like `assoc`/`update`: `pass`, `stir-in`,
    `recover`, `pour-in`, `spill`, `log/log`. These chain with `->`:
    `(-> (grab x) (pass step) (stir-in f) (recover fallback))`.
  - a function over many items takes them last, like `map`: `gather-with`.
    These chain with `->>`.
  - a function that calls another with arguments takes them last, like
    `apply`/`swap!`, so its options come first: `(fill {:name "job"} f x)`.
  - a small helper meant for `partial` takes its fixed value first
    (`hide-secret`, `contains-word?`, `scrub-with`); see below.
  Name functions so they read right in a chain: `(-> order (pour-in shipping))`.
- Write pipelines with `->` and `->>`, not nested inside-out calls. Put
  every step on its own line, aligned under the first argument, even for a
  single step (`cond->` bodies take the usual 2-space indent instead):
  ```clojure
  (->> xs
       (map f)
       (filter p)
       vec)
  ```
  A threading form shouldn't close mid-line with more arguments after it:
  when it sits inside a larger call, bind it in a `let` or break the outer
  call too. When the threaded value would land in the middle of an argument
  list, use a `let` binding instead of `(#(f a % b))` or `as->`. Leave
  conditionals and single calls as they are. (Code inside docstrings and the
  README stays on one line where it reads better.)
- Don't use the `#(...)` anonymous function shorthand anywhere (source,
  tests, docs, docstrings). Write `(fn [entry] ...)` with a meaningful
  parameter name; avoid shadowing an outer binding.
- Inline `fn` or named helper:
  - keep an inline `fn` when its body is one short expression, it is used
    once, and especially when it closes over locals;
  - extract a named, docstringed helper when the body has its own branching
    (`cond`, a real `if`) or spans more than a line or two, when the same
    logic appears twice, when a name would explain *why*, or when it is worth
    testing on its own.
  - order a helper's arguments so the captured value comes first; then call
    sites can use `(partial helper captured)` instead of a lambda, e.g.
    `(some (partial contains-word? lower-input) words)`.
- Namespace aliases: `type` for `bucket.core.type`, `options` for
  `bucket.core.options`, `m` for `monad` inside `bucket.monad`, `monad`
  for `bucket.monad` in `bucket.clj` and its tests; `error`, `writer`
  and `instrument` for `monad.error`, `monad.writer` and `monad.instrument`.

### Docs and tests

- Docstrings state behaviour and options with defaults, in full at the
  public front door; the code behind it points there in a line
  (`"bucket/pass: bind for Buckets, ..."`). Internal functions get one line;
  a second only for a why the code can't show (a secret, laziness, the
  monad laws). Internal namespace docstrings say what the namespace is for
  in a few lines, unless the public docs send readers there (the strategy
  table, the `Pour` protocol, the error kinds, `bucket.log.limit`).
- Every function gets a test, extracted helpers included: one `deftest`
  per function, named after it (a name that shadows clojure.core goes in
  the ns's `:refer-clojure :exclude`; `thrown?` would break clojure.test's
  `(is (thrown? ...))`, so its test is `entry-thrown?` or the like). Private
  ones are called through their var: `(@#'bucket.log.filter/compares? :lte 1 2)`.
- Inside a deftest, every assertion sits in a `testing` block labelled
  `"standard: ..."` (the call as a user would usually make it, so a
  reader learns the function from it) or `"edge: ..."` (inputs that probe
  the implementation: empty, nil, failed buckets, misuse, limits). The
  standard blocks come first. A test that finds a bug doesn't assert the
  buggy behaviour: report it and fix the code.
- Keep docs in step with code: README (including its repository tree),
  namespace docstrings, AGENTS.md, the pages in `docs/` and the skill.
- The skill in `plugin/skills/bucket/` is how users' agents learn bucket,
  and they trust it over reading the source. Every functional change to
  the library updates it in the same pass, never later: a public function
  added, renamed or removed; an option or default; an error kind; what
  printed output looks like; any behaviour a user's code relies on
  (skipping, what fails, what throws). Where to write it:
  - `references/api.md`: the signature, options and defaults (above all)
  - `SKILL.md`: the "You have / Use" table and the gotchas, when the change
    affects how code is written
  - `references/patterns.md` (and `instrumenting.md`, `operating.md`,
    `planning.md`): any recipe the change alters
  Then:
  - describe only the library as it is now: replace what changed rather
    than noting it. The skill has no history (old names, "newest
    additions", signs of an older version) and no dates or commit shas.
  - bump the skill's version in its three manifests, together:
    `.claude-plugin/plugin.json`, `.codex-plugin/plugin.json` and
    `gemini-extension.json` (minor for a new or changed name or behaviour,
    patch for wording). The skill is listed in the stoating/plugins
    marketplace (Claude Code, Copilot and Codex catalogs there), which points
    at the mirror repository and carries no version: a new plugin or a
    renamed one is added there, not here.
  - check: grep the skill for every public name you added, renamed or
    removed, so none is missing or stale.
  Purely internal changes (refactors, tests, internals with no visible
  effect) leave the skill alone.
- A `docs/` page is a walkthrough for a newcomer, with the sections: What
  this page calls (every function the examples use, one line each),
  Signature and options (a `no-run` block with the call forms, then a table
  of every option: its default and what it does; "No options." when it
  takes none), How it
  works (the internals step by step, and what the output will show), The
  monad underneath (only for monad operations: the `monad` op on
  `bucket-monad/instance` next to the bucket function, same input, then the
  bucket ideas that aren't part of the monad), Before: the legacy code (the
  `legacy.signup` call as it is), After: with `<fn>` (the same work with
  the function), optionally In code written for bucket (`signup`), and See
  also. The example code (and the users `ann`, `bob`, `cy`, `dee`) is in
  `docs/setup.clj`.
- Show whole outputs, as a program would produce them: end examples with
  `(spouts/spill bucket)` and give its complete `;; prints:`
  block, rather than picking parts out of a bucket with `map`/`filter`.
  Results are `;; =>`, throws `;; throws: Class: message`; `...` stands for
  timestamps, ids and stack traces. Write each example as a `->` chain
  (or `let`), one bucket call per line, and give every bucket call an
  aligned end-of-line `;;` comment saying how to read it: what it does and
  which bucket comes out (a new one, or the same one continued).
  `docs/check.clj` verifies all of it,
  printed output line by line. A new public function gets a page and a
  line in `docs/README.md`.

### How to work with the maintainer

- The library is not released (pre-1.0), so there are no users to keep
  compatible with: breaking changes are fine. Replace old names and options
  outright; don't keep deprecated aliases, shims or "old syntax" paths.
- Changes to the public API (names, arguments, macros to functions) are
  fine when asked for, but say what breaks and update the README, the docs/
  pages, the skill (see Docs and tests) and tests in the same pass.
- Nothing is committed unless asked.

## Working on it

Development happens in the devenv shell (`devenv shell`, or direnv): it
provides every tool at the version in `devenv.lock`, on Linux, macOS and
Windows through WSL. Scripts for developers are written for babashka, not
bash, so they don't depend on the platform's shell.

- Run all tests: `clojure -M:test` (cognitect test-runner over `test/`),
  then `bb test:lib`, the same suite under babashka. Record the
  test/assertion counts before and after a change. A test that only the JVM
  can run (it creates the JVM's own errors, or checks names rebuilt from
  compiled classes) goes in a `<name>_jvm_test.clj` next to `<name>_test.clj`;
  `bb test:lib` skips those files. Anything else is written to pass in both,
  e.g. with steps defined by `defn` rather than `let`-bound lambdas when a
  test asserts on a step's name.
- Lint: `, clj-kondo --lint src test` should report no warnings. A test that
  evaluates something for its effect (realizing a lazy seq, say) asserts on
  the value instead of discarding it.
- REPL: `clojure -M:nrepl` starts nREPL with CIDER middleware (writes
  `.nrepl-port`); clojure-mcp (`:mcp` alias) connects through it. Agents
  connect to it through `agent-config <agent>` (claude, codex, copilot,
  gemini), which writes the agent's own config (`.mcp.json` for Claude Code
  and Copilot CLI, `.codex/config.toml`, `.gemini/settings.json`); none of
  these are committed. Each developer lists their agents in
  `devenv.local.nix` (not committed; see `devenv.local.nix.example`), and the
  shell installs them and runs `agent-config` for them. The agent names live
  in two places, `agentPackages` in `devenv.nix` and `agents` in
  `bb/src/agent_config.clj`: keep them in step. `bb test:bb` runs the script's
  tests. After moving
  or renaming namespaces, the running REPL still holds the old ones: restart
  it or `(clojure.tools.namespace.repl/refresh)` (tools.namespace is only on
  the classpath with the `:dev` and `:nrepl` aliases).
- Dependencies: keep `:deps` to what `src` loads at runtime (clj-ulid,
  cheshire, clojure), and to libraries babashka can load. Dev-only tools go
  in aliases.
- Releasing (the README only tells users how to install; the steps live
  here). Bucket is `io.github.stoating/bucket` on Clojars, with API docs on
  cljdoc and a GitHub release per version, made by flow-bucket's release
  flow (`.github/workflows/release.yml`, config in
  `.github/flow/release.edn`). In order:
  1. On `main`, with every change committed and pushed: write the notes,
     `release-notes/<version>.md`, on what changed for users (breaking
     changes first) with the install snippet. If the skill changed, bump its
     version in its three manifests (see Docs and tests). Commit and push.
  2. Run the Release workflow by hand (Actions > Release > Run workflow)
     with the version. It checks the branch, the tag and the notes, sets the
     version in the files `release.edn` lists (`build.clj`, the README's
     install section, the skill's `SKILL.md` and
     `references/instrumenting.md`), runs every check of
     `.github/flow/checks.edn`, commits "Release <version>", tags it
     `v<version>`, deploys to Clojars, pushes, publishes the GitHub release
     (titled "bucket <version>", the jar attached), and asks cljdoc to build.
     The checks run in a job with no secrets; the publish job then waits for
     the maintainer's approval (the `release` environment) before it gets
     the `CLOJARS_USERNAME` and `CLOJARS_TOKEN` secrets (a Clojars deploy
     token scoped to `io.github.stoating/bucket`,
     <https://clojars.org/tokens>), and only its deploy step sees them; the
     token never goes through an agent. The workflow pins flow-bucket, bucket
     and fun-bucket to commits: move the pins on purpose.
     The deploy comes before the push, so a rejected deploy leaves nothing
     pushed: fix it and run the workflow again.
  3. Run the Sync skill workflow by hand: a push made by a workflow starts no
     other workflow, so the release commit (which sets the skill's install
     version) doesn't sync the skill on its own.
  4. Check it: <https://clojars.org/io.github.stoating/bucket> shows the
     version, its SHA-256 matches the jar attached to the GitHub release,
     a fresh project (an empty `:mvn/local-repo`, and a `bb.edn`) loads it,
     and `https://cljdoc.org/d/io.github.stoating/bucket/<version>` builds.
  A version on Clojars can't be replaced or deleted: a fix is a new
  version.
- CI: `.github/workflows/test.yml` calls flow-bucket's reusable checks
  workflow on every push and pull request; the checks it runs (both test
  suites, `bb test:bb`, `bb types:check`, the docs check, lint) are listed in
  `.github/flow/checks.edn`. A new check is a line there. The flow pins the
  Clojure CLI and babashka to the versions in `devenv.lock`: when devenv
  updates them, set the new versions in `.github/flow/checks.edn`
  (`:tools {:clojure-cli ... :bb ...}`, over flow-bucket's defaults).
  Run the same checks locally with
  `bb --config ../flow-bucket/bb.edn flow start checks .github/flow/checks.edn`,
  then `... flow checks/01-run` and `... flow checks/02-report`.
- Docs pages are checked, not generated: run `clojure -M docs/check.clj`
  after changing behaviour; it should end with "0 failing".
- Moving namespaces: use `git mv`, then update every reference (`src`,
  `test`, `docs`, README, docstrings, fully qualified symbols like
  `bucket.log.secret/*secret-keys*`), and also strings that embed namespace
  names (expected skip/trace messages in tests, `tracer-namespaces`).
