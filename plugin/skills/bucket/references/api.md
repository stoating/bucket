# Bucket API reference

Every public function, with its arguments and options. Written for bucket
0.1.0, as of December 2026 (newest additions: `b/check`, the `:invalid`
error kind, and running in babashka). The library is pre-1.0: if the user's
installed version disagrees with this page, its docstrings win (see "Checking
the installed version" in SKILL.md).

Contents
- Namespaces and aliases
- The data: bucket, log entry, error entry
- `bucket`: grab, fail, failed?, bucket?, pass, stir-in, brigade, consolidate,
  bucketize, recover, check, gather, gather-with, print, funnel!, unfunnel!, fill,
  with-funnels
- `bucket.wrap`: wrap, wrap-ns
- `bucket.log`: log, debug/info/warning/error/critical, filter, print
- `bucket.spouts`: spill, drain-*, pour-in
- `bucket.spouts.reserve`: serialize-bucket, summarize, log-metrics,
  collect-logs, collect-errors
- `bucket.error`: handle, ?, reported?, thrown?, invalid?, misuse?
- `bucket.export`: logs, errors, traces
- `bucket.log.secret`, `bucket.log.limit`
- `monad`, `monad.instrument`, `bucket.core.monad`: the generic layer
- Strategies: :meta, :logs, :errors, :on-failure, :grab-args

## Namespaces and aliases

```clojure
(require '[bucket :as b]                    ; the core: grab, pass, stir-in, ...
         '[bucket.log :as log]              ; add, filter and print log entries
         '[bucket.spouts :as spouts]        ; spill, drain-*, pour-in
         '[bucket.wrap :refer [wrap wrap-ns]]
         '[bucket.log.secret :as secret]    ; mark, flag-keys!
         '[bucket.log.limit :as limit]      ; size limits for logged values
         '[bucket.spouts.reserve :as reserve]
         '[bucket.error :as error]
         '[bucket.export :as export])
```

`bucket` excludes `clojure.core/print` (it has its own `print`), so alias it
rather than `:refer :all`.

## The data

A bucket is a plain map:

```clojure
{:id     "01KCB8..."   ; ULID string, always present
 :name   "order-7"     ; only when given
 :meta   {}            ; your metadata
 :value  42            ; anything
 :logs   [...]         ; log entries
 :errors [...]}        ; error entries; non-empty means failed
```

Log entry: `{:time 1797083856086 :level :info :value "message" :depth 0}`,
plus `:call {:event :enter|:exit :fn "ns/name"}` on the `-->`/`<--` lines of
traced calls, and `:bucket "<id>"` when it came from another bucket during a
gather/pour. The message is under **`:value`**, not `:message`.

Error entry: what you pass, normalized to a map with a `:kind`. An exception
`e` becomes `{:kind :reported :exception e :message (ex-message e)}`, a
string becomes `{:kind :reported :message s}`, a map stays as it is (put a
`:message` in it) with `:kind :reported` added when missing, `nil` becomes
`{:kind :reported}`. Bucket makes the other kinds itself: `:thrown` for
an exception it caught inside a step (`pass`, `wrap`, `fill`, `bucketize`,
...), `:invalid` for a value `check` rejected or a caught exception whose
ex-data (or a cause's) has `:bucket.error/invalid true` (a validation
library's own exceptions stay `:thrown`), `:misuse` when it was called wrongly (a step returned a non-bucket,
`consolidate` on a non-bucket, a `recover` handler returned a non-bucket).
Any kind fails the bucket. Entries from another bucket carry
`:bucket "<id>"`.

## `bucket`

### `(b/grab)`, `(b/grab value & opts)`
A new bucket. Options: `:name` string, `:meta` map, `:logs` vector,
`:errors` vector. The first argument is always the value: `(b/grab :meta)`
holds `:meta`; `(b/grab nil :errors ["x"])` for options on a nil value.
Unknown options throw with a "did you mean" hint; a lone map after the value
throws.

### `(b/fail bucket & errors)`
The bucket with errors appended and `:value` nil.

### `(b/failed? bucket)`, `(b/bucket? x)`
`failed?`: `:errors` is non-empty. `bucket?`: a map with `:id`, `:logs` and
`:errors`.

### `(b/pass bucket step & opts)`  (bind)
`step` takes the value and returns a bucket. Its value and errors are taken,
its logs appended; the result keeps the incoming bucket's `:id`/`:name`.
A step that throws or returns a non-bucket makes the bucket fail with an
explanatory error (`pass: the step must return a bucket (use grab), but it
returned ...`). Options: `:meta` (default `:merge`), `:on-failure` (`:skip`
default, `:continue`, `[:continue-if pred]`), `:log-skip?` (default true).

### `(b/stir-in bucket f)`  (fmap)
Apply a plain function to the value. Exceptions become errors. Skipped (with a
warning) on a failed bucket. No options.

### `(b/brigade step & steps)`  (Kleisli composition)
A new step: `((brigade f g h) x)` is `(-> (f x) (b/pass g) (b/pass h))`.
Runs nothing until called. Throws up front if a step isn't a function.
Brigades nest and work anywhere a step does.

### `(b/consolidate bucket & opts)`  (join)
Flatten a bucket holding a bucket. Non-bucket value: fails with an error.
Option `:meta`.

### `(b/bucketize f & opts)`  (lift)
`((b/bucketize f) b1 b2 ...)` calls `(f v1 v2 ...)`; plain arguments are
grabbed; the result continues `b1`; skipped if any argument failed;
exceptions become errors; `f` may return a value or a bucket. Options:
`:meta`, `:log-skip?`, `:grab-args` (`:auto` default, `:never`, `:always`),
`:unmark-args` (`:auto` default, `:never`), `:fn-name`, and `:fail-fast? true`
(exactly the plain monad's lift: a new bucket with only the first failed
argument's errors, no skip warning, `f`'s result as the value as it is; not
combinable with `:meta`/`:log-skip?`). Options come **after** `f` (unlike
`wrap`).

### `(b/recover bucket f & opts)`  (catchError)
If the bucket failed, `(f errors)` gets the errors vector and returns a
bucket that replaces the failure: successful clears the errors (an `:info`
log records what was recovered from), failed replaces them. A successful
bucket passes through untouched. If `f` (or the `:when` predicate) throws or
`f` returns a non-bucket, the original errors are kept and the new one
added. Options: `:meta`, and `:when pred`: `f` is only called when `pred`
accepts **every** error entry, else the bucket is returned unchanged, still
failed. `(b/recover b fallback :when error/reported?)` handles expected
failures without hiding exceptions or misuse. `:when` must be a function
(a keyword like `:reported` is refused).

### `(b/check bucket valid? & opts)`
Calls `(valid? value)`. Truthy: the bucket is returned unchanged. Otherwise
the bucket fails (value `nil`) with one entry `{:kind :invalid :message ...
:data ...}`. A failed bucket skips the check (logged, like `pass`). If
`valid?` or `:explain` throws, the bucket fails with that exception
(`:thrown`). Options: `:message` string (default `"check failed: <name of
valid?>"`), `:explain` fn of the value whose result becomes `:data`,
`:log-skip?`. Any predicate works, so do schema libraries, with no bucket
dependency on them: malli `(b/check b (m/validator User) :explain
(m/explainer User))`, spec `(b/check b (partial s/valid? ::user) :explain
(partial s/explain-data ::user))`. Not a schema stored on the bucket: check
where the shape matters, and `recover ... :when error/invalid?` to handle
bad input.

### `(b/gather buckets & opts)`  (sequence)
A **new** bucket whose value is the vector of the inputs' values. Looks at
every input: collects all errors, all logs (tagged with `:bucket`), merges
meta. Options: `:logs` (`:concat` default, `:chronological`, `:take-first`,
`:take-last`, `:drop`, `[:keep-if pred]`, fn), `:meta`, `:errors`
(`:collect` default, `:take-first`, fn), and `:fail-fast? true`: stop at
the first failed bucket exactly like the plain monad (its errors, the logs
before it, nil value); not combinable with `:logs`/`:meta`/`:errors`.

### `(b/gather-with step xs & opts)`  (mapM)
Call `step` on each item (each call protected like `pass`) and gather.
Same options as `gather`. Collects **every** failure, not just the first;
with `:fail-fast? true` it stops at the first and never calls `step` on the
later items (use it when a step has effects that must not run after a
failure).

### `(b/print bucket & opts)`
Print the whole bucket, secrets redacted. `:out` (`:both` default,
`:stdout`, `:file`, `:none`), `:dir`, `:name`, `:timestamp?`.

### `(b/funnel! & targets)`, `(b/unfunnel! & targets)`
Targets: namespace symbols (`'my.ns`) or vars (`#'my.ns/f`). Funneled
functions behave exactly as before; inside `fill` their calls are recorded.
Global (all threads see it). `unfunnel!` with no arguments undoes everything.
Skips macros, multimethods, protocol methods; `clojure.*` and bucket's own
namespaces can't be funneled. Returns the vars changed.

### `(b/fill f & args)`, `(b/fill opts f & args)`
Call `(f args...)` and return a **new** bucket: the value (or the exception
that escaped `f` as the error), captured stdout, and every funneled call made
inside, as a nested `-->`/`<--` trace. Exceptions propagate through the
user's code as before (their try/catch still works). Follows `future` and
`pmap`. Options map first: `:name`, `:meta`, `:log-limits`, `:args-limits`,
`:return-limits`, `:secret-keys`, `:check-secrets?`, `:log-return?`,
`:capture-stdout?`. Unlike `wrap`, `fill` does **not** unwrap
`secret/mark`ed arguments: funneled code gets the `Secret` object. Pass the
function, not its result: `(b/fill (f x))`
throws. A block of code: `(b/fill (fn [] ...))`. As a step:
`(partial b/fill f)`.

### `(b/with-funnels targets thunk)`
Funnel `targets` while calling `thunk` (a zero-argument fn), then undo.

## `bucket.wrap`

### `wrap`
```clojure
(wrap f a b ...)        ; call now -> bucket
(wrap opts f a b ...)   ; options FIRST, as a map
(wrap f)                ; reusable fn of values/buckets -> bucket (a step)
(wrap opts f)
```
Grabs plain arguments; skips (with a warning) when an argument bucket failed;
logs `--> name`, `args: [...]`, captured stdout, `returning: ...`,
`<-- name`; exceptions become errors; a returned bucket is merged like
`pass`. The result continues the first argument bucket if there is one,
otherwise it's a new bucket. Wrapped calls inside a wrapped call nest.
Because options come first, a map argument is never mistaken for options:
`(wrap count {:a 1})` => 1; a map used *as* the function needs
`(wrap {} {:a 1} :a)`.

| Option | Default | Effect |
|---|---|---|
| `:meta` | `:merge` | how argument and returned meta combine |
| `:grab-args` | `:auto` | `:never` requires buckets, `:always` grabs buckets too |
| `:catch-error?` | true | exceptions become `:errors` |
| `:log-args?` | true | `args:` line |
| `:log-return?` | true | `returning:` line |
| `:log-function?` | true | `-->`/`<--` lines |
| `:redirect-stdout?` | true | capture printed output into the logs |
| `:log-limits`, `:args-limits`, `:return-limits` | `{}` | size limits, see `bucket.log.limit` |
| `:check-secrets?` | true | redact password-like values in args/return lines |
| `:secret-keys` | `#{}` | map keys always logged as `<redacted>` |
| `:unmark-args` | `:auto` | pass marked secrets unwrapped; `:never` passes them marked |
| `:fn-name` | from `f` | name in trace lines and skip warnings (in babashka, an anonymous or local `f` is named `fn`: pass this to name it) |

### `(wrap-ns 'my.ns)`, `(wrap-ns opts 'my.ns)`
A sorted map from each public function's name (keyword) to its wrapped
version: `(:parse-line steps)`. The namespace doesn't change. Wrapped
functions call through the var. Macros, multimethods and non-function vars
are left out. The namespace must be loaded (`require` it first).

## `bucket.log`

`(log/log sink message & opts)`: append an entry to a log vector **or a
bucket** and return it. Options: `:level` (`:debug` `:info` (default)
`:warning` `:error` `:critical`), `:depth` (defaults to the previous entry's),
`:check-secrets?` (replace a password-looking message with
`* log redacted *`).

`log/debug`, `log/info`, `log/warning`, `log/error`, `log/critical`:
`(log/info sink message & opts)`, same options minus `:level`. They thread:
`(-> (b/grab x) (log/info "loaded"))`. Note `log/error` adds a log line at
level error; it does **not** fail the bucket (use `b/fail` or `:errors`).

`(log/filter sink & criteria)`: keep entries matching every criterion, each a
`[comparison target]` pair. `:level` (`:lte`/`:gte`/`:eq`, a level),
`:depth` (`:lte`/`:gte`/`:eq`, a number), `:time` (`:lte`/`:gte`/`:eq`, an
`Instant` or epoch millis), `:value` (`:eq`/`:neq`, a regex or string).
`(log/filter b :level [:gte :warning])`. Returns the same kind of sink.

`(log/print sink & opts)`: `:out`, `:dir`, `:name`, `:timestamp?`,
`:format` (`:text` `:json-lines` `:ecs` `:otel`), `:spacing`.

## `bucket.spouts`

### `(spouts/spill bucket & opts)`
Print/write the parts and **return the value**. Each part option takes
`:none` `:stdout` `:file` `:both`.

| Option | Default | Notes |
|---|---|---|
| `:out` | `:both` | sets value, logs and errors at once. **`:both` writes files** |
| `:value-out`, `:log-out`, `:error-out` | `:out` | errors only printed when there are any |
| `:meta-out`, `:id-out`, `:name-out`, `:bucket-out`, `:trace-out` | `:none` | `:trace-out` writes OTLP spans |
| `:format` | `:text` | `:json-lines`, `:ecs`, `:otel` for logs and errors |
| `:exit` | `:continue` | `:fail`/`:success`: **System/exit** when the bucket has errors (scripts only) |
| `:dir` | `out/<name>/` or `./logs` etc. | directory for files |
| `:name` | bucket's name, else id | base file name |
| `:timestamp?` | true | prefix file names with a timestamp |
| `:require-value` | false | throw when `:value` is nil |
| `:spacing` | 4 | spaces per nesting level in text logs |

Output order: id, name, logs, meta, errors, value, whole bucket, traces.
Text log line format: `<timestamp> INFO    :message`.

### Drains
`drain-value`, `drain-logs`, `drain-errors`, `drain-id`, `drain-name`,
`drain-meta`, `drain-timestamp`: one part of the bucket.

### `(spouts/pour-in to from & opts)`
Pour `from` into `to`; the result continues `to`. Values combine by type
with `:type :auto`: function from → `(from to)`; map+map merged (to wins);
sequential → from's items then to's; set union; nil → the other; else
`[from to]`. Options: `:type` (`:auto` `:stir-in` `:gather` `:drop` fn),
`:logs`, `:errors`, `:meta` (also `:snapshot`), `:name`. Extend
`bucket.spouts.pour/Pour` (`pour-value [from to]`) for your own types.

## `bucket.spouts.reserve`

- `(reserve/serialize-bucket b & opts)`: EDN (default) or `:format :json`;
  `:out`, `:dir`, `:name`. Exceptions written as data; secrets redacted.
- `(reserve/summarize b)`: `{:id :meta :log-count :error-count :value-type}`.
- `(reserve/log-metrics b)`: counts per level, first/last timestamp, span.
- `(reserve/collect-logs buckets)`, `(reserve/collect-errors buckets)`:
  every entry, tagged with its bucket id.

## `bucket.error`

- `(error/handle sink & opts)`: report errors of a bucket or error vector;
  `:out`, `:exit`, `:format`, file options. What `spill` uses for errors.
- `(error/? sink)`: any errors?
- `(error/reported? entry)`, `(error/thrown? entry)`, `(error/invalid? entry)`,
  `(error/misuse? entry)`: the entry's `:kind`; made for `recover`'s `:when`.

## `bucket.export`

`(export/logs b fmt)`, `(export/errors b fmt)` with fmt `:json-lines`,
`:ecs`, `:otel`: the records as maps. `(export/traces b)`: an OTLP traces
document (map). A bucket is one trace (its ULID id becomes the trace id);
each `wrap`/`fill` call is a span, nested by caller; every record carries
`trace.id`/`span.id`.

## `bucket.log.secret`

- `(secret/mark v)`: prints as `<redacted>` everywhere (pr, str, logs,
  spill, serialization). `@marked` or `(secret/reveal x)` to use it
  (`reveal` works on plain values too). `wrap`/`bucketize` unwrap marked
  arguments at any depth of maps/vectors/sets/lists (not lazy seqs) and hide
  the revealed strings from everything recorded during the call.
- `(secret/flag-keys! :k ...)`, `(secret/unflag-keys! :k ...)`,
  `(binding [secret/*secret-keys* #{:k}] ...)`: keys always redacted.
  Exact match (`:pw` ≠ `"pw"`).
- Limits: a function's *returned* secret is stored plainly in `:value`
  (mark it again); strings under 4 characters are only hidden as whole
  values; output a function prints is redacted for marked values only, not
  flagged keys.

## `bucket.log.limit`

Defaults: `:max-items 25`, `:max-depth 6`, `:max-string 200`,
`:max-lines 40`, `:max-chars 4000`, `:realize :never`. A map overrides the
keys it names (`nil` turns one off), `false` turns all off.
`(limit/unlimited x)`, `(limit/with-limits x {...})` per value (collections
only); `(binding [limit/*limits* ...] ...)` per scope.
`:realize` `:never` (default; lazy values shown as `<lazy, unrealized>`),
`:shown`, `:all` (realize the whole value, so exceptions inside a lazy
result land in the bucket; never finishes on infinite seqs).

## The generic monad layer

For when another monad fits better than a bucket (an Either for lookups,
say):

- `monad/Monad` protocol: `(pure [m v])`, `(bind [m mv f])`. Derived ops
  take the instance first: `monad/fmap`, `monad/join`, `monad/>=>`,
  `monad/sequence-m`, `monad/map-m`, `monad/lift`.
- `monad.error/MonadError`: `throw-error`, `catch-error`.
  `monad.writer/MonadWriter`: `tell`.
- `monad.instrument/instrument [m f]`: f returning monadic values
  (exceptions become failures if `m` implements MonadError).
  `instrument/traced [m f]`: also `tell`s each call event (needs
  MonadWriter). `(instrument/instrument-ns m 'ns)` /
  `(instrument/instrument-ns m 'ns instrument/traced)`: a map like `wrap-ns`.
- `bucket.core.monad/instance`: the bare Bucket monad (no skip logs).

## Strategies

| Option | Values |
|---|---|
| `:meta` | `:merge` (default, later wins), `:take-first`, `:take-last`, `[:take-if pred]`, `(fn [metas] ...)` |
| `:logs` (gather, pour-in) | `:concat` (default), `:chronological`, `:take-first`, `:take-last`, `:drop`, `[:keep-if pred]`, `(fn [log-vectors] ...)` |
| `:errors` (gather, pour-in) | `:collect` (default), `:take-first`, `(fn [error-vectors] ...)` |
| `:on-failure` (pass) | `:skip` (default), `:continue`, `[:continue-if pred]` (pred gets the errors) |
| `:grab-args` (wrap, bucketize) | `:auto` (default), `:never`, `:always` |

Skip warnings everywhere: `(binding [bucket.core.step/*log-skips?* false] ...)`.
