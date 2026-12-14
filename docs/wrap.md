# `wrap`

`wrap` calls an ordinary function and gives you a bucket with the whole
call recorded: when it started and ended, its arguments, what it printed,
what it returned, or the exception it threw.

## What this page calls

- `legacy/register-all` and `legacy/check-email`: existing code. They take
  and return users, print as they go, and throw when a check fails.
- `signup/register`, `signup/greeting`: a step and a plain function
  written for bucket.
- `wrap`: the function this page is about.
- `secret/mark`: marks a value as secret.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(wrap f & args)             ; call f now, returning a bucket
(wrap options f & args)     ; the same, with an options map first
(wrap f)                    ; a function of buckets or values, returning a bucket
(wrap options f)            ; the same, with options
```

The options map comes first, so arguments are never taken for options; a
zero-argument `f` is called as `((wrap f))`. The options:

| Option | Default | What it does |
|---|---|---|
| `:grab-args` | `:auto` | How arguments become buckets. `:auto` grabs each argument that isn't a bucket; `:never` requires buckets (anything else throws); `:always` grabs every argument, so a bucket reaches `f` as a value. |
| `:meta` | `:merge` | How the arguments' metas and the returned bucket's combine: `:merge` (later meta wins), `:take-first`, `:take-last`, `[:take-if pred]` (the first meta `pred` accepts), or a function of the vector of metas. |
| `:log-skip?` | `true` | Log a `:warning` when `f` isn't called because an argument failed. |
| `:fn-name` | from `f` | The name in the `-->` / `<--` lines and skip warnings. By default `f`'s `:name` metadata, or a name rebuilt from its class. |
| `:catch-error?` | `true` | Turn exceptions into errors. |
| `:log-args?` | `true` | Log the `args:` line. |
| `:log-return?` | `true` | Log the `returning:` line (not when the call failed). |
| `:log-function?` | `true` | Log the `-->` / `<--` lines. |
| `:redirect-stdout?` | `true` | Capture what `f` prints into the logs. |
| `:log-limits` | `{}` | Size limits for the `args:` and `returning:` lines, over the defaults: a map of some of `:max-items` 25, `:max-depth` 6, `:max-string` 200, `:max-lines` 40, `:max-chars` 4000 (`nil` turns one off), or `false` for no limits. |
| `:args-limits` | `{}` | The same, for the `args:` line only. |
| `:return-limits` | `{}` | The same, for the `returning:` line only. |
| `:check-secrets?` | `true` | Redact values in the `args:` and `returning:` lines that look like passwords, keys or tokens. |
| `:secret-keys` | `#{}` | Map keys whose values are always logged as `<redacted>`, at any depth. |
| `:unmark-args` | `:auto` | `:auto` passes values marked with `secret/mark` to `f` unwrapped; `:never` passes them still marked, for functions that deref them. |

## How `wrap` works

When the call happens:

1. **Make every argument a bucket**: plain values are grabbed, buckets are
   used as they are. If an argument bucket failed, `f` isn't called (a
   warning says so) and the errors carry over.
2. **Log `--> name`**, then `args: [...]`, with secrets shown as
   `<redacted>`.
3. **Call `f`** on the plain values, with everything it prints captured
   into the logs (indented under the `-->` line) instead of going to the
   console. Marked secrets reach `f` unwrapped.
4. **Log `returning: ...`** and `<-- name`. If `f` threw, the exception
   becomes the bucket's error instead, and there is no `returning:` line.
5. If `f` returned a bucket, it is used as is (its logs are added), so
   wrapping a step only adds the trace.

The result continues the first argument's bucket (its id and name).

Common options: `:log-args?`, `:log-return?`, `:log-function?`,
`:redirect-stdout?` (all default `true`), `:secret-keys`, `:log-limits`,
`:fn-name`, `:grab-args`. See the docstring for the full list.

[`bucketize`](bucketize.md) is `wrap` without steps 2 to 4: it is the
monad operation lift, and `wrap` adds the tracing on top.

## The monad underneath

Calling a plain function and recording the call isn't specific to
buckets. [src/monad/instrument.clj](../src/monad/instrument.clj) has it
for any monad that can fail and carry a log (one implementing
`monad.error/MonadError` and `monad.writer/MonadWriter`, as the Bucket
monad does): `instrument/traced` runs the function, turns an
exception into a failure, and `tell`s one log entry for each event of the
call: `-->`, `args:`, each printed line, `returning:` and `<--`.
`wrap` is `instrument/traced` on the Bucket monad:

```clojure
(def traced-register-all (instrument/traced bucket-monad/instance legacy/register-all))  ;; traced: register-all, returning buckets

(-> (traced-register-all [ann bob])  ;; call register-all: a new bucket, one log entry per event
    (spouts/spill :out :stdout))     ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :args: [[{:name "Ann", :email "ann@example.com", :age 34} {:name "Bob", :age 40}]]
;;   ... INFO    :creating account for Ann
;;   ... INFO    :<-- legacy.signup/register-all
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil

(-> (wrap legacy/register-all [ann bob])  ;; the same call through wrap
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                            {:name "Bob", :age 40}]]
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/register-all
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

The same events, the same error. Bucket ideas that are not part of
`traced`:

- **Layout**: the body of a call is indented under its `-->` line, and
  wrapped calls made inside it nest further in.
- **Secrets and size**: arguments and return values are rendered with
  marked values and `:secret-keys` redacted and within `:log-limits`;
  marked arguments reach the function unwrapped.
- **Arguments may be buckets**: plain values are grabbed, the result
  continues the first argument's bucket, and if an argument already failed
  the call is skipped with a warning.
- **A function that returns a bucket** has its logs and errors kept, so
  wrapping a step only adds the trace.

## Before: the legacy code

```clojure
(legacy/register-all [ann dee])
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   creating account for Ann
;;   creating account for Dee

(legacy/register-all [ann bob])
;; throws: ExceptionInfo: no email for Bob
;; prints:
;;   creating account for Ann
```

## After: with `wrap`

The same calls, unchanged, wrapped:

```clojure
(-> (wrap legacy/register-all [ann dee])  ;; call register-all: a new bucket with the result and trace
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                            {:name "Dee", :email "dee@example.com", :age 52}]]
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    creating account for Dee
;;   ... INFO    :    returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;                                {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   === Bucket Value ===
;;   [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;    {:name "Dee", :email "dee@example.com", :age 52, :active? true}]

(-> (wrap legacy/register-all [ann bob])  ;; register-all throws: a new bucket with the trace and the error
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                            {:name "Bob", :age 40}]]
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/register-all
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

Nothing reached the console while the legacy code ran: its output is in
the logs, in order, between the call's `-->` and `<--` lines.

Keep secrets out of the record. Marked values, and the values of keys
named in `:secret-keys`, are logged as `<redacted>`:

```clojure
(defn charge [card amount]
  (println "charging" amount)
  {:charged amount :last4 (subs card 15)})

(-> (wrap charge (secret/mark "4242 4242 4242 4242") 2.0)  ;; charge gets the real card number; the log doesn't
    (spouts/spill :out :stdout))                           ;; print the bucket; return its value
;; => {:charged 2.0, :last4 "4242"}
;; prints:
;;   ... INFO    :--> docs.page.wrap/charge
;;   ... INFO    :    args: [<redacted> 2.0]
;;   ... INFO    :    charging 2.0
;;   ... INFO    :    returning: {:charged 2.0, :last4 "4242"}
;;   ... INFO    :<-- docs.page.wrap/charge
;;   === Bucket Value ===
;;   {:charged 2.0, :last4 "4242"}

(-> (wrap {:secret-keys #{:card}} identity {:user "Ann" :card "4242 4242 4242 4242"})  ;; :card is redacted in the logs
    (spouts/spill :out :stdout))                                                       ;; print the bucket; return its value
;; => {:user "Ann", :card "4242 4242 4242 4242"}
;; prints:
;;   ... INFO    :--> clojure.core/identity
;;   ... INFO    :    args: [{:user "Ann", :card <redacted>}]
;;   ... INFO    :    returning: {:user "Ann", :card <redacted>}
;;   ... INFO    :<-- clojure.core/identity
;;   === Bucket Value ===
;;   {:user "Ann", :card "4242 4242 4242 4242"}
```

`(wrap f)` makes a reusable, safe version of a legacy function, which is
also a step for [`pass`](pass.md):

```clojure
(def check-email (wrap legacy/check-email))  ;; check-email, returning a traced bucket

(-> (check-email bob)             ;; it throws: a new bucket with the trace and the error
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/check-email
;;   ... INFO    :    args: [{:name "Bob", :age 40}]
;;   ... INFO    :<-- legacy.signup/check-email
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

## In code written for bucket

Wrapping a plain function makes it a step, with its call traced next to
the logs of the steps around it:

```clojure
(-> (b/grab ann)                     ;; a new bucket holding Ann
    (b/pass signup/register)         ;; run register on the contents; pour its result and logs into this bucket
    (b/pass (wrap signup/greeting))  ;; run greeting on the contents, traced; pour its result and trace in
    (spouts/spill :out :stdout))     ;; print the bucket; return its value
;; => "Welcome, Ann!"
;; prints:
;;   ... INFO    :email ok for Ann
;;   ... INFO    :age ok for Ann
;;   ... INFO    :created account for Ann
;;   ... INFO    :--> signup/greeting
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}]
;;   ... INFO    :    returning: "Welcome, Ann!"
;;   ... INFO    :<-- signup/greeting
;;   === Bucket Value ===
;;   "Welcome, Ann!"
```

## See also

[`wrap-ns`](wrap-ns.md) (every function of a namespace) ·
[`bucketize`](bucketize.md) (the same without tracing) · [`fill`](fill.md)
(trace without changing the code) · [index](README.md)
