# Bucket API reference

Every public function, with its arguments and options.

Contents
- Namespaces and aliases
- The data: bucket, log entry, error entry
- `bucket`: grab, fail, failed?, bucket?, pass, stir-in, brigade, consolidate,
  bucketize, recover, check, gather, gather-with, print, trace!, untrace!, fill,
  with-tracing
- `bucket.wrap`: wrap, wrap-ns (and step, trace, the same as in `bucket`)
- `bucket.log`: log, debug/info/warning/error/critical, filter, print
- `bucket.spouts`: spill, drain-*, pour-in
- `bucket.spouts.extra`: serialize-bucket, summarize, log-metrics,
  collect-logs, collect-errors
- `bucket.error`: handle, ?, reported?, thrown?, invalid?, misuse?
- `bucket.export`: logs, errors, traces, lines, print-traces
- `bucket.log.secret`, `bucket.log.limit`, `bucket.opts`
- `monad`, `monad.instrument`, `bucket.monad`: the generic layer
- Combining and choosing: :meta-fn, :logs-fn, :errors-fn, :continue-if, :grab-if, :throw-if

## Namespaces and aliases

```clojure
(require '[bucket :as b]                    ; the core: grab, pass, stir-in, ...
         '[bucket.log :as log]              ; add, filter and print log entries
         '[bucket.spouts :as spouts]        ; spill, drain-*, pour-in
         '[bucket.wrap :refer [wrap wrap-ns]]
         '[bucket.log.secret :as secret]    ; mark, flag-keys!
         '[bucket.log.limit :as limit]      ; size limits for logged values
         '[bucket.record :as record]        ; recording functions (wrap's and fill's :record-fn)
         '[bucket.spouts.extra :as extra]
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
and `:bucket "<id>"` when it came from another bucket during a
gather/pour. The message is under **`:value`**, not `:message`.

Entries recorded by `wrap`, `trace` and `fill`, and skips, also carry
`:kind` and `:fn`, and their `:value` is **data**, not text; the text
lines are made only when printed (`log/render`):

```clojure
{:kind :enter  :fn "demo.billing/vat" :value nil  :depth 1 :call {:event :enter :fn "demo.billing/vat"} ...}  ; --> demo.billing/vat
{:kind :args   :fn "demo.billing/vat" :value [100] :depth 2 ...}                                           ;     args: [100]
{:kind :output :fn "demo.billing/vat" :value "computing" ...}                                              ;     computing
{:kind :return :fn "demo.billing/vat" :value 19.0 :depth 2 ...}                                            ;     returning: 19.0
{:kind :exit   :fn "demo.billing/vat" :value nil :caller "demo.billing/invoice-total" ...}                 ; <-- demo.billing/vat (demo.billing/invoice-total)
{:kind :skip   :fn "clojure.core/inc" :level :warning :value "skipped pass clojure.core/inc: the bucket has 1 error"}
```

Match on `:kind` and `:fn` in tests. A failed call has no `:return`
entry.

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
The bucket with errors appended and `:value` nil. With no errors, one
`:reported` error without a message is added, so it is always failed.

### `(b/failed? bucket)`, `(b/bucket? x)`
`failed?`: `:errors` is non-empty. `bucket?`: a map with `:id`, `:logs` and
`:errors`.

### `(b/pass bucket step & opts)`  (bind)
`step` takes the value and returns a bucket. Its value and errors are taken,
its logs appended; the result keeps the incoming bucket's `:id`/`:name`.
A step that throws or returns a non-bucket makes the bucket fail with an
explanatory error (`pass: legacy.signup/check-email returned ..., not a
bucket. A step must return a bucket: make a plain function a step with b/step
or b/wrap`). Options: `:meta-fn` (default `merge`), `:continue-if` (a predicate
on each error entry; default `(constantly false)`: skip). A skipped step is always
recorded as a `:warning` entry of `:kind :skip`.

### `(b/stir-in bucket f)`  (fmap)
Apply a plain function to the value. Exceptions become errors. Skipped (with a
warning) on a failed bucket. No options.

### `(b/brigade step & steps)`  (Kleisli composition)
A new step: `((brigade f g h) x)` is `(-> (f x) (b/pass g) (b/pass h))`.
Runs nothing until called. Throws up front if a step isn't a function.
Brigades nest and work anywhere a step does.

### `(b/consolidate bucket & opts)`  (join)
Flatten a bucket holding a bucket. Non-bucket value: fails with an error.
Option `:meta-fn`.

`:throw-if pred`, in `step`, `trace`, `bucketize`, `wrap` and `fill`: an
exception propagates when `(pred exception)` is truthy, else it becomes the
error. Without it every exception becomes the error, as with every bucket
operation; `:throw-if any?` lets them all through.

### `(b/step f & opts)`  (a Kleisli arrow)
`((b/step f) x)` calls `(f x)` and returns a bucket: its value what `f`
returned, its logs the lines `f` printed (`:output` entries), its error
what `f` threw (`thrown`). A bucket `f` returns is joined. Marked
arguments reach `f` unwrapped, their text hidden from its logs and errors.
No trace (add one with `b/trace`). Turns legacy functions into steps that
read like ones written for bucket: `(b/pass b (b/step legacy/check-email))`,
or lined up with `brigade`. Options after `f`: `:capture-stdout?` (true),
`:throw-if`, `:record-fn`, `:fn-name`, `:unwrap-secrets?` (`false`
default: marked arguments reach `f` still marked). It is `monad.error/attempting` on the Bucket monad plus stdout
capture.

### `(b/trace step & opts)`
The step with each call recorded: `--> name`, `args:`, the step's own
logs (nested), `returning:` (none when it failed), `<-- name`. A step in,
a step out; works on steps written for bucket and on `(b/step f)` alike,
and they read the same. Options after the step: `:record-fn`, `:fn-name`,
`:throw-if`. It is `monad.instrument/traced` on the Bucket
monad. `wrap` is `(b/bucketize (b/trace (b/step f)))`.

### `(b/bucketize f & opts)`  (lift)
`((b/bucketize f) b1 b2 ...)` calls `(f v1 v2 ...)`; plain arguments are
grabbed; the result continues `b1`; skipped if any argument failed;
exceptions become errors; `f` may return a value or a bucket (joined).
What `f` prints isn't captured and marked arguments reach it marked: lift a
step, `(b/bucketize (b/step f))`, for those. Options:
`:meta-fn`, `:grab-if` (a predicate on each argument; default
`(complement b/bucket?)`, `(constantly false)` requires buckets),
`:throw-if` (`any?`: like `monad/lift`), `:fn-name`, and `:fail-fast? true`
(exactly the plain monad's lift: a new bucket with only the first failed
argument's errors, no skip warning, `f`'s result as the value as it is; not
combinable with `:meta-fn`). Options come **after** `f` (unlike
`wrap`).

### `(b/recover bucket f & opts)`  (catchError)
If the bucket failed, `(f errors)` gets the errors vector and returns a
bucket that replaces the failure: successful clears the errors (an `:info`
log records what was recovered from), failed replaces them. A successful
bucket passes through untouched. If `f` (or the `:recover-if` predicate) throws or
`f` returns a non-bucket, the original errors are kept and the new one
added. Options: `:meta-fn`, and `:recover-if pred`: `f` is only called when `pred`
accepts **every** error entry, else the bucket is returned unchanged, still
failed. `(b/recover b fallback :recover-if error/reported?)` handles expected
failures without hiding exceptions or misuse. `:recover-if` must be a function
(a keyword like `:reported` is refused).

### `(b/check bucket valid? & opts)`
Calls `(valid? value)`. Truthy: the bucket is returned unchanged. Otherwise
the bucket fails (value `nil`) with one entry `{:kind :invalid :message ...
:data ...}`. A failed bucket skips the check (logged, like `pass`). If
`valid?` or `:explain` throws, the bucket fails with that exception
(`:thrown`). Options: `:message` string (default `"check failed: <name of
valid?>"`), `:explain` fn of the value whose result becomes `:data`. Any predicate works, so do schema libraries, with no bucket
dependency on them: malli `(b/check b (m/validator User) :explain
(m/explainer User))`, spec `(b/check b (partial s/valid? ::user) :explain
(partial s/explain-data ::user))`. Not a schema stored on the bucket: check
where the shape matters, and `recover ... :recover-if error/invalid?` to handle
bad input.

### `(b/gather buckets & opts)`  (sequence)
A **new** bucket whose value is the vector of the inputs' values. Looks at
every input: collects all errors, all logs (tagged with `:bucket`), merges
meta. Options: `:logs-fn` (default `log/combine`, or `log/chronological`,
or any fn of the log vectors), `:meta-fn`, `:errors-fn` (default `concat`),
and `:fail-fast? true`: stop at the first failed bucket exactly like the
plain monad (its errors, the logs before it, nil value); not combinable
with `:logs-fn`/`:meta-fn`/`:errors-fn`.

### `(b/gather-with step xs & opts)`  (mapM)
Call `step` on each item (each call protected like `pass`) and gather.
Same options as `gather`. Collects **every** failure, not just the first;
with `:fail-fast? true` it stops at the first and never calls `step` on the
later items (use it when a step has effects that must not run after a
failure).

### `(b/print bucket & opts)`
Print the whole bucket, secrets redacted. `:out` (`:both` default,
`:stdout`, `:file`, `:none`: note it writes a file by default, unlike
`spill`), `:dir` (default `out/<bucket-name>`, or `./bucket` when
unnamed), `:name`, `:timestamp?`. For a REPL look, `(b/print b :out :stdout)`.

### `(b/trace! & targets)`, `(b/untrace! & targets)`
Targets: namespace symbols (`'my.ns`) or vars (`#'my.ns/f`). Traced
functions behave exactly as before; inside `fill` their calls are recorded.
Global (all threads see it). `untrace!` with no arguments undoes everything.
Skips macros, multimethods, protocol methods; `clojure.*` and bucket's own
namespaces can't be traced. Returns the vars changed.

### `(b/fill f & args)`, `(b/fill opts f & args)`
Call `(f args...)` and return a **new** bucket: the value (or the exception
that escaped `f` as the error), captured stdout, and every traced call made
inside, as a nested `-->`/`<--` trace. A traced function that returns a
bucket (code written for bucket) is traced as `wrap` traces it: its log
lines inside the call, `returning:` its value, its errors on the `<--`
line; the call's lines travel in that bucket, so `pass` keeps them in
order. When `f` returns a bucket, `fill` pours it in (no bucket in a
bucket). Exceptions propagate through the
user's code as before (their try/catch still works). Follows `future` and
`pmap`. Options map first: `:name`, `:meta`, `:capture-stdout?`,
`:record-fn` (see "Recording functions"), `:stream-fn` (a function of
each log entry, called as soon as it is final while `f` runs, once per
entry of the new bucket, in its order, with `*out*` as outside `fill`:
`(fn [entry] (log/print [entry] :out :stdout))` prints the trace as it
happens; what it throws is ignored). What is printed is the log
function's choice (see "Log functions"); a traced function's `:bucket/show-return` var metadata
says what its `returning:` line shows. Like `wrap` by default, `fill` does
**not** unwrap `secret/mark`ed arguments: traced code gets the `Secret`
object. Pass the
function, not its result: `(b/fill (f x))`
throws. A block of code: `(b/fill (fn [] ...))`. As a step:
`(partial b/fill f)`. With nothing traced, `(b/fill f x)` is
`((b/step f) x)`; what you trace decides what else is traced.

### `(b/with-tracing targets thunk)`
Trace `targets` while calling `thunk` (a zero-argument fn), then undo.

## `bucket.wrap`

`bucket.wrap` also has `step` and `trace`; `b/step` and `b/trace` are the
same functions.

### `wrap`
```clojure
(wrap f a b ...)        ; call now -> bucket
(wrap opts f a b ...)   ; options FIRST, as a map
(wrap f)                ; reusable fn of values/buckets -> bucket (a step)
(wrap opts f)
```
`(b/bucketize (b/trace (b/step f)))`, with the options shared out.
Grabs plain arguments; skips (with a warning) when an argument bucket failed;
records `--> name`, the arguments, captured stdout, the returned value and
`<-- name` as data entries (values copied, secrets already redacted); exceptions become errors; a returned bucket is merged like
`pass`. The result continues the first argument bucket if there is one,
otherwise it's a new bucket. Wrapped calls inside a wrapped call nest.
Because options come first, a map argument is never mistaken for options:
`(wrap count {:a 1})` => 1; a map used *as* the function needs
`(wrap {} {:a 1} :a)`.

| Option | Default | Effect |
|---|---|---|
| `:meta-fn` | `merge` | how argument and returned meta combine |
| `:grab-if` | `(complement bucket?)` | `(constantly false)` requires buckets, `(constantly true)` grabs buckets too |
| `:throw-if` | none | exceptions become `:errors`, except those `(pred e)` lets through; `any?` lets all through |
| `:capture-stdout?` | true | capture printed output into the logs |
| `:unwrap-secrets?` | `false` | marked secrets reach `f` still marked; `true` gives `f` their plain values, for plain functions that use one. Logs and errors show `<redacted>` either way |
| `:record-fn` | `(record/standard)` | what is recorded of args, printed lines, the return (see "Recording functions") |
| `:fn-name` | from `f` | name in trace lines and skip warnings (in babashka, an anonymous or local `f` is named `fn`: pass this to name it) |

A var with `{:bucket/show-return f}` metadata, `(fn [value] shown)` such as
`count`, records that instead of the returned value. The metadata is read
from what `wrap` is given: `(wrap #'rows x)`, `wrap-ns` and traced vars
under `fill` see it, `(wrap rows x)` (the bare function) doesn't. A view that throws
records `<could not be logged: ...>`; the call still succeeds.

### Recording functions
A recording function decides what `wrap` and `fill` (`:record-fn`) record
of each `:args`, `:output` and `:return` entry: a function of one entry
(`:kind`, `:fn`, `:depth`, the raw `:value`) returning it, changed or not,
with `:limits` to cut the value to, or nil to leave it out. `-->`/`<--`
are always recorded; secrets are redacted after it, whatever it returns;
if it throws, the entry is `<could not be logged: ...>`.
- `(record/standard & opts)`: `:args?`, `:output?`, `:return?` (default
  true), `:limits` (a limits map, or `{:args {...} :output {...} :return
  {...}}`; includes `:realize`). Default: every value whole.

### Log functions
A log function takes the log entries and returns the entries to print.
`spill` and `log/print` take one as `:log-fn`, default `(log/standard)`.
- `(log/standard & opts)`: `:limits` (a limits map over the defaults, `false`
  for none, or `{:args {...} :return {...}}`), `:note-passed?` (default true:
  `returning: (passing previous result)` when a call only hands up the
  collection a nested traced call just returned), `:spacing` (default 4,
  spaces per nesting level in text lines), `:enter-fn` / `:exit-fn` (the text
  of the `-->` / `<--` line, a function of the `:enter` / `:exit` entry; default
  `log/enter-line` / `log/exit-line`, callable from your own).
- Parts, to build your own: `(log/pipeline & parts)` left to right;
  `(log/without & kinds)` (kinds `:enter :args :output :return :exit :skip`);
  `(log/only & criteria)` (as `log/filter`); `(log/each f)` (`f` of one entry,
  nil drops it); `(log/limited limits)` / `(log/limited :args|:return limits)`;
  `log/note-passed`; `log/render` (entries to lines; parts after it see text);
  `(log/indented spacing)`.
  `log/standard` is `(log/pipeline log/note-passed (log/limited ...) log/render (log/indented ...))`.
- Usually: a filter in front of the standard one.
  `(log/pipeline (log/without :args :return) (log/standard))` for only
  `-->`/`<--` and printed output; `(log/pipeline (log/without :skip) (log/standard))`
  to hide skip warnings.

### `(wrap-ns 'my.ns)`, `(wrap-ns opts 'my.ns)`
A sorted map from each public function's name (keyword) to its wrapped
version: `(:parse-line steps)`. The namespace doesn't change. Wrapped
functions call through the var. Macros, multimethods and non-function vars
are left out. The namespace must be loaded (`require` it first).

## `bucket.log`

`(log/log sink message & opts)`: append an entry to a log vector **or a
bucket** and return it. Options: `:level` (`:debug` `:info` (default)
`:warning` `:error` `:critical`), `:depth` (defaults to the previous entry's),
`:check-secrets?` (replace a password-looking text message with
`* log redacted *`; in a data message, only the values that look secret
become `<redacted>`, keys kept: `true` strict, parts of words count, so
"compass" is hidden; `:lenient` whole secret words only).

`log/debug`, `log/info`, `log/warning`, `log/error`, `log/critical`:
`(log/info sink message & opts)`, same options minus `:level`. They thread:
`(-> (b/grab x) (log/info "loaded"))`. Note `log/error` adds a log line at
level error; it does **not** fail the bucket (use `b/fail` or `:errors`).

`(log/filter sink & criteria)`: keep entries matching every criterion, each a
`[comparison target]` pair. `:level` (`:lte`/`:gte`/`:eq`, a level),
`:depth` (`:lte`/`:gte`/`:eq`, a number), `:time` (`:lte`/`:gte`/`:eq`, an
`Instant` or epoch millis), `:value` (`:eq`/`:neq`, a regex or string).
`(log/filter b :level [:gte :warning])`. Returns the same kind of sink.

`(log/combine & log-vectors)`: several buckets' logs as one vector, in
order, shared history (the same entries at the start of two vectors, as
from one parent bucket) once: the default `:logs-fn` of gather, pour-in,
bucketize and wrap. `(log/chronological & log-vectors)`: the same, sorted
by `:time`.

`(log/print sink & opts)`: `:out`, `:dir`, `:name`, `:timestamp?`,
`:format` (`:text` `:json-lines` `:ecs` `:otel`), `:log-fn`.

## `bucket.spouts`

### `(spouts/spill bucket & opts)`
Print/write the parts and **return the value**. `:stdout` and `:file` each
take a map, or just its vector of `:parts`: the bucket's keys (`:id :name
:logs :meta :errors :value`, or any other key it has), `:bucket` (the whole
bucket) and `:traces` (OTLP spans). `:format` (`:text`, `:json-lines`,
`:ecs`, `:otel`) is for logs and errors; other parts are EDN. Errors are
printed only when there are any.

| Option | Default | Notes |
|---|---|---|
| `:stdout` | `{:parts [:logs :errors :value] :format :text}` | what is printed to stdout |
| `:file` | `{:parts [] :format :json-lines :path (spouts/path)}` | what is written to files: none by default |
| `:error-exit` | nil | an exit status (0-255): **System/exit** with it when the bucket has errors, after everything is printed (scripts only) |
| `:throw-fn` | `(spouts/throw-when)` | a throw function, `(fn [bucket] ...)`, run last, after printing: it throws to stop the caller, or returns so spill gives the value. `(spouts/throw-when)` never throws; `(spouts/throw-when :error)` throws an ex-info describing the errors when there are any, `:nil` when the value is nil, `:error-or-nil` either (a script's step stops; the process goes on, unlike `:error-exit`) |
| `:log-fn` | `(log/standard)` | a log function, entries -> entries to print, any `:format` and the traces (see "Log functions"). Only printed logs change (the `:bucket` part keeps all) |
| `:error-fn` | `(error/standard)` | an error function, error entries -> entries to print, any `:format` and the traces (see "Error functions") |

`:path` is a path function, `{:bucket :part :ext :time}` -> the file's path
(`:time` is the spill's, the same for every part). `(spouts/path & opts)` is
the standard one: `<dir>/<timestamp>-<name>-<part>.<ext>`, with `:dir`
(default `"."`, the working directory), `:name` (default the bucket's name, else id) and
`:timestamp?` (default true). Each written file's path is printed.

`:throw-fn` is a throw function, bucket -> anything, run after everything is
printed. `(spouts/throw-when)` is the standard one and never throws;
`(spouts/throw-when :error)` throws `spill: the bucket failed: <the errors>`
when the bucket has errors, `:nil` throws `spill: the bucket's value is nil`,
`:error-or-nil` checks the errors first, then the value.

Output order, whatever the vectors' order: id, name, logs, meta, errors,
value, other keys, whole bucket, traces; each to stdout, then its file.
`spouts/default-parts` is `[:logs :errors :value]`. Text log line format:
`Sun Dec 20 15:58:56 2026 - INFO    :message` (level padded to 7, nested
lines indented after the colon; a data message, a map or a vector, is
pretty-printed, its lines under its start; JSON formats keep it as data). Errors: `error 1/2 (thrown): <message>`,
then `from bucket: <id>` and up to 5 stack frames. EDN parts get a header
such as `=== Bucket Value ===`.

### Drains
`drain-value`, `drain-logs`, `drain-errors`, `drain-id`, `drain-name`,
`drain-meta`, `drain-timestamp`: one part of the bucket.

### `(spouts/pour-in to from & opts)`
Pour `from` into `to`; the result continues `to`. Values combine by type
with `:type :auto`: function from → `(from to)`; map+map merged (to wins);
sequential → from's items then to's; set union; nil → the other; else
`[from to]`. Options: `:type` (`:auto` `:stir-in` `:gather` `:drop` fn),
`:logs-fn`, `:errors-fn`, `:meta-fn` (or `:snapshot? true`), `:name`. Extend
`bucket.spouts.pour/Pour` (`pour-value [from to]`) for your own types.

## `bucket.spouts.extra`

- `(extra/serialize-bucket b & opts)`: EDN (default) or `:format :json`;
  `:out`, `:dir`, `:name`. Exceptions written as data; secrets redacted.
- `(extra/summarize b)`: `{:id :meta :log-count :error-count :value-type}`.
- `(extra/log-metrics b)`: counts per level, first/last timestamp, span.
- `(extra/collect-logs buckets)`, `(extra/collect-errors buckets)`:
  every entry, tagged with its bucket id.

## `bucket.error`

- `(error/handle sink & opts)`: report errors of a bucket or error vector;
  `:out`, `:error-exit`, `:format`, `:error-fn`, file options. What `spill` uses
  for errors.
- Error functions: `(error/standard & opts)`, `:max-frames` (default 5,
  `:all` for every frame; the rest is `... N more frames`). Parts:
  `(error/pipeline & parts)`, `(error/each f)` (`f` of one entry, nil
  drops it), `(error/without & kinds)`, `(error/frames n)`. Entries in,
  entries out, before the format renders them; secrets they hid stay hidden
  and secret-looking text in messages is redacted, whatever it returns.
- `(error/? sink)`: any errors?
- `(error/reported? entry)`, `(error/thrown? entry)`, `(error/invalid? entry)`,
  `(error/misuse? entry)`: the entry's `:kind`; made for `recover`'s `:recover-if`.

## `bucket.export`

`(export/logs b fmt)`, `(export/errors b fmt)` with fmt `:json-lines`,
`:ecs`, `:otel`: the records as maps. `(export/traces b)`: an OTLP traces
document (map). A bucket is one trace (its ULID id becomes the trace id)
and its root span; each `wrap`/`fill` call is a child span of the call it
was made in, the entries logged inside it its events; every record carries
the trace and span ids. `(export/lines data)`: that data as JSON text, one
line per object. `(export/print-traces b & opts)`: write the traces, with
`:out` (`:both` default), `:dir`, `:name`, `:timestamp?` like `log/print`;
returns the bucket. Most code needs only spill's `:format` and `:traces`
part.

## `bucket.log.secret`

- `(secret/mark v)`: prints as `<redacted>` everywhere (pr, str, logs,
  spill, serialization). `@marked` or `(secret/reveal x)` to use it
  (`reveal` works on plain values too). `wrap`/`step` pass marked arguments
  still marked by default, so nothing leaks; with `:unwrap-secrets? true` they
  unwrap them at any depth of maps/vectors/sets/lists (not lazy seqs) and
  hide the revealed strings from everything recorded during the call (not
  from what the function returns).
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
only; on the logged value itself they also set the line's `:max-lines` and
`:max-chars`, so a `:bucket/show-return` view returning `(limit/with-limits v
{:max-lines nil})` is never cut); `(binding [limit/*limits* ...] ...)` per scope.
`:realize` `:never` (default; lazy values shown as `<lazy, unrealized>`),
`:shown`, `:all` (realize the whole value, so exceptions inside a lazy
result land in the bucket; never finishes on infinite seqs). `:realize`
applies when a call is recorded (`(record/standard :limits {:realize :all})`
as `:record-fn`, or bind `limit/*limits*`); size limits apply when it is
recorded if the recording function sets them, and when it is printed (the
log function's `:limits`).

## `bucket.opts`: options for your own functions

For a library or tool built on bucket that wants bucket's option checking:
`(opts/keyword-args "my-fn" args)` turns `& args` into a map and throws a
clear message (keywords only, never values) when they don't pair up;
`(opts/check! "my-fn" #{:a :b} options)` throws on an unknown key with a
"did you mean" hint; `(opts/check-choice! "my-fn" :mode [:x :y] v)` throws
unless `v` is one of the choices.

## The generic monad layer

For when another monad fits better than a bucket (an Either for lookups,
say):

- `monad/Monad` protocol: `(pure [m v])`, `(bind [m mv f])`. Derived ops
  take the instance first: `monad/fmap`, `monad/join`, `monad/>=>`,
  `monad/arr` (a plain function as a Kleisli arrow, `pure` after `f`),
  `monad/sequence-m`, `monad/map-m`, `monad/lift`.
- `monad.error/MonadError`: `throw-error`, `catch-error`;
  `monad.error/attempting` (a plain function as an arrow that fails
  instead of throwing).
  `monad.writer/MonadWriter`: `tell`.
- `monad.instrument/instrument [m f]`: f returning monadic values
  (exceptions become failures if `m` implements MonadError).
  `instrument/traced [m f]`: also `tell`s each call event (needs
  MonadWriter). `(instrument/instrument-ns m 'ns)` /
  `(instrument/instrument-ns m 'ns instrument/traced)`: a map like `wrap-ns`.
- `bucket.monad/instance`: the bare Bucket monad (no skip logs).

## Strategies

| Option | Values |
|---|---|
| `:meta-fn` | a function called with the metas in order: `merge` (default, later wins), `(fn [m & _] m)` (keep the first), ... |
| `:logs-fn` (gather, pour-in) | a function called with the log vectors in order: `log/combine` (default, shared history once), `log/chronological`, `(constantly [])`, ... |
| `:errors-fn` (gather, pour-in) | a function called with the error vectors in order: `concat` (default), `(fn [& es] (first (filter seq es)))` (first failing only), ... |
| `:continue-if` (pass) | a predicate on each error entry; the step runs on a failed bucket when it accepts every one. Default `(constantly false)` |
| `:grab-if` (wrap, bucketize) | a predicate on each argument: `(complement bucket?)` (default), `(constantly false)`, `(constantly true)`, ... |

Skip warnings are always recorded; hide them where they are printed with
`(log/without :skip)` in the log function.
