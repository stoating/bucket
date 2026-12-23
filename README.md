# 🪣 Bucket

[![Clojars Project](https://img.shields.io/clojars/v/io.github.stoating/bucket.svg)](https://clojars.org/io.github.stoating/bucket)
[![cljdoc](https://cljdoc.org/badge/io.github.stoating/bucket)](https://cljdoc.org/d/io.github.stoating/bucket)
[![Test](https://github.com/stoating/bucket/actions/workflows/test.yml/badge.svg)](https://github.com/stoating/bucket/actions/workflows/test.yml)

Errors and logs as values for Clojure: every bucket carries a value
together with its own logs, errors and metadata.

A bucket is a plain map. Its value travels with the log of how it was made,
the errors if something failed, and any metadata you attach, such as a
request id, a user or a job name. Each step of a pipeline adds to the
bucket. Once a step fails, the steps after it are skipped, and each skip is
logged. Nothing is thrown at you: failures are data you can look at,
combine and recover from.

At the end you **spill** the bucket: you get the value, and its logs and
errors go where you need them. Print them to the console, write them to
files, or both, as readable text or as JSON lines, Elastic Common Schema or
OpenTelemetry for your monitoring.

Bucket can also trace existing code without changing it, so you can see
what a legacy function did, with which arguments, before you touch it.

Underneath, a bucket is a monad: an error monad and a writer monad in one.
Failures short-circuit the steps after them, and logs and metadata pile up
as the steps run. It satisfies the monad laws, and the tests check them. You
don't need to know any of this to use it: the API uses plain words
(`grab`, `pass`, `stir-in`) instead of monad terms. If you do know monads,
[The vocabulary](#the-vocabulary) maps each name to its monad operation.

Each section below explains an idea in a few sentences. Open its
**Example** to see the code and its real output.

## Start with the code you have

### Leave the old code alone and watch it

Take some ordinary Clojure that signs users up. It checks each user's email
and age, then creates their account, printing as it goes and throwing when a
check fails. Give it four users, two of them with a problem: Bob has no
email and Cy is under 18. The first problem stops everything: Ann's account
is created, Bob's missing email throws, Cy's problem is never reported, and
Dee is never signed up.

Before you change anything, bucket can show you what that code actually
does. `trace!` marks its functions to be recorded, and `fill` calls one and
records every traced call it makes: the arguments, what was printed, what
came back and where the exception was thrown. The code itself is unchanged,
and outside `fill` it behaves exactly as before.

<details>
<summary>Example</summary>

The existing code:

```clojure
(ns legacy.signup)

(defn check-email [{:keys [name email] :as user}]
  (when-not email
    (throw (ex-info (str "no email for " name) {:name name})))
  (println "email ok for" name)
  user)

(defn check-age [{:keys [name age] :as user}]
  (when (< age 18)
    (throw (ex-info (str name " is under 18") {:name name :age age})))
  (println "age ok for" name)
  user)

(defn create-account [user]
  (println "creating account for" (:name user))
  (assoc user :active? true))

(defn register [user]
  (-> user
      check-email
      check-age
      create-account))

(defn register-all [users]
  (mapv register users))
```

Calling it today:

```clojure
(def ann {:name "Ann" :email "ann@example.com" :age 34})
(def bob {:name "Bob" :age 40})                          ; no email
(def cy  {:name "Cy" :email "cy@example.com" :age 15})   ; under 18
(def dee {:name "Dee" :email "dee@example.com" :age 52})

(legacy.signup/register-all [ann bob cy dee])
;; prints: email ok for Ann
;;         age ok for Ann
;;         creating account for Ann
;; throws: ExceptionInfo: no email for Bob
```

The same call, watched by bucket:

```clojure
(require '[bucket :as b]
         '[bucket.spouts :as spouts])

(b/trace! 'legacy.signup)                                   ; record legacy.signup's functions, inside fill

(-> (b/fill legacy.signup/register-all [ann bob cy dee])     ; call it as usual, but into a bucket
    (spouts/spill))                             ; print what happened

(b/untrace!)                                                ; stop recording
```

```
... INFO    :--> legacy.signup/register-all
... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
                         {:name "Bob", :age 40}
                         {:name "Cy", :email "cy@example.com", :age 15}
                         {:name "Dee", :email "dee@example.com", :age 52}]]
... INFO    :    --> legacy.signup/register
... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
... INFO    :        --> legacy.signup/check-email
... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
... INFO    :            email ok for Ann
... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34}
... INFO    :        <-- legacy.signup/check-email (legacy.signup/register)
... INFO    :        --> legacy.signup/check-age
... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
... INFO    :            age ok for Ann
... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34}
... INFO    :        <-- legacy.signup/check-age (legacy.signup/register)
... INFO    :        --> legacy.signup/create-account
... INFO    :            args: [{:name "Ann", :email "ann@example.com", :age 34}]
... INFO    :            creating account for Ann
... INFO    :            returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
... INFO    :        <-- legacy.signup/create-account (legacy.signup/register)
... INFO    :        returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
... INFO    :    <-- legacy.signup/register (legacy.signup/register-all)
... INFO    :    --> legacy.signup/register
... INFO    :        args: [{:name "Bob", :age 40}]
... INFO    :        --> legacy.signup/check-email
... INFO    :            args: [{:name "Bob", :age 40}]
... ERROR   :            threw ExceptionInfo: no email for Bob
... INFO    :        <-- legacy.signup/check-email (legacy.signup/register, threw)
... INFO    :    <-- legacy.signup/register (legacy.signup/register-all, threw)
... INFO    :<-- legacy.signup/register-all (threw)
error 1/1 (thrown): ExceptionInfo: no email for Bob
  ex-data: {:name "Bob"}
  stacktrace:
clojure.lang.ExceptionInfo: no email for Bob
...

=== Bucket Value ===
nil
```

</details>

### Refactor it to work with buckets

When you're ready to change the code, you can go one level at a time: first
put buckets around the existing checks, then rewrite the checks themselves
to work with buckets. Either way, nothing stops at the first problem any
more: you get both errors back at once, and Ann and Dee are signed up.

#### Start at the top: keep the checks as plain functions

The checks can stay plain functions, user in and user out, throwing when
something is wrong: the legacy ones already are. Only `register` changes:
it grabs the user once and runs each check with `stir-in`, and
`gather-with` runs it for every user. An exception becomes the bucket's
error, and the checks after it are skipped, each skip logged.

<details>
<summary>Example</summary>

```clojure
(defn register [user]
  (-> (b/grab user)                                  ; a new bucket holding the user
      (b/stir-in legacy.signup/check-email)          ; run the plain check on the user, unchanged
      (b/stir-in legacy.signup/check-age)            ; skipped (and logged) once a check has thrown
      (b/stir-in legacy.signup/create-account)))

(-> (b/gather-with register [ann bob cy dee])        ; register every user
    (spouts/spill))                     ; print what happened
```

```
email ok for Ann
age ok for Ann
creating account for Ann
email ok for Cy
email ok for Dee
age ok for Dee
creating account for Dee
... WARNING :skipped stir-in legacy.signup/check-age: the bucket has 1 error
... WARNING :skipped stir-in legacy.signup/create-account: the bucket has 1 error
... WARNING :skipped stir-in legacy.signup/create-account: the bucket has 1 error
error 1/2 (thrown): ExceptionInfo: no email for Bob
  from bucket: 01m9rnqag6gdcapskj7nk6q61z
  ex-data: {:name "Bob"}
  stacktrace:
clojure.lang.ExceptionInfo: no email for Bob
...
error 2/2 (thrown): ExceptionInfo: Cy is under 18
  from bucket: 01m9rnqag7try72yf6f1jh68nz
  ex-data: {:name "Cy", :age 15}
  stacktrace:
clojure.lang.ExceptionInfo: Cy is under 18
...

=== Bucket Value ===
[{:name "Ann", :email "ann@example.com", :age 34, :active? true}
 nil
 nil
 {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

</details>

That's a lot for no change to the checks. What you give up is what the checks could tell you:

- What the checks print isn't captured: "email ok for", "creating account
  for" go straight to the terminal, so the log doesn't say what passed.
  Use [`b/step`](docs/step.md) to get it into the logs, or
  [`wrap`](docs/wrap.md) to trace the calls too.
- A failure is an exception, so the errors are `thrown`, with a stack
  trace, rather than `reported`. That matters for `recover`'s `:when` (see
  [Recovering from a failure](#recovering-from-a-failure)).

#### Go deeper: rewrite the checks as steps

Rewrite each check as a *step*: it returns a bucket holding the user and a
log entry, or a failed bucket holding the reason. `register` then runs
the steps, and the example shows two ways to write it: with `pass`, or
with `brigade`.

Now every user has a story: what passed, what failed, and which steps were
skipped because of it. A failed check returns the same `ex-info` the legacy
code threw, with the same data, but as a value in `:errors` instead of
throwing it, so the error is `reported`: an expected outcome that
`recover`'s `:when error/reported?` can handle.

You don't have to rewrite everything at once: legacy functions can sit in
a bucket pipeline while you replace them one by one (see
[Replacing legacy code piece by piece](#replacing-legacy-code-piece-by-piece)).

<details>
<summary>Example</summary>

```clojure
(ns signup
  (:require [bucket :as b]
            [bucket.log :as log]))

(defn check-email [{:keys [name email] :as user}]
  (if email
    (-> (b/grab user)                                  ; a bucket holding the user
        (log/info (str "email ok for " name)))         ; and a log entry saying so
    (b/grab nil :errors [(ex-info (str "no email for " name)    ; a failed bucket: the same error
                                  {:name name})])))             ; as before, reported, not thrown

(defn check-age [{:keys [name age] :as user}]
  (if (>= age 18)
    (-> (b/grab user)
        (log/info (str "age ok for " name)))
    (b/grab nil :errors [(ex-info (str name " is under 18")
                                  {:name name :age age})])))

(defn create-account [user]
  (-> (b/grab (assoc user :active? true))
      (log/info (str "creating account for " (:name user)))))
```

Then `register`, in one of two ways. They do exactly the same, so pick one.

**Either** with `pass`, like the plain version with `stir-in`: `pass` runs
a step and pours the bucket it returns, logs and errors included, into
this one.

```clojure
(defn register [user]
  (-> (b/grab user)                                  ; a new bucket holding the user
      (b/pass check-email)                           ; run the step on the user; pour its result and logs in
      (b/pass check-age)                             ; skipped (and logged) once a step has failed
      (b/pass create-account)))
```

**Or** with `brigade`, which lines the three steps up into one step (it
only lines up steps; plain functions are chained with `stir-in`):

```clojure
(def register (b/brigade check-email check-age create-account))
```

Either way, register every user:

```clojure
(-> (b/gather-with signup/register [ann bob cy dee])   ; register every user
    (spouts/spill))                        ; print what happened
```

```
... INFO    :email ok for Ann
... INFO    :age ok for Ann
... INFO    :creating account for Ann
... WARNING :skipped pass signup/check-age: the bucket has 1 error
... WARNING :skipped pass signup/create-account: the bucket has 1 error
... INFO    :email ok for Cy
... WARNING :skipped pass signup/create-account: the bucket has 1 error
... INFO    :email ok for Dee
... INFO    :age ok for Dee
... INFO    :creating account for Dee
error 1/2 (reported): ExceptionInfo: no email for Bob
  from bucket: 01m9rpcqsq3khz5rx3gc2zxq7y
  ex-data: {:name "Bob"}
  stacktrace:
clojure.lang.ExceptionInfo: no email for Bob
{:name "Bob"}
 at signup$check_email.invokeStatic ...
...
error 2/2 (reported): ExceptionInfo: Cy is under 18
  from bucket: 01m9rpcqsrsx51xdt5thhenh13
  ex-data: {:name "Cy", :age 15}
  stacktrace:
clojure.lang.ExceptionInfo: Cy is under 18
{:name "Cy", :age 15}
 at signup$check_age.invokeStatic ...
...

=== Bucket Value ===
[{:name "Ann", :email "ann@example.com", :age 34, :active? true}
 nil
 nil
 {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

</details>

### Watch the refactored code too

The refactored code can be watched the same way, with the nested trace you
saw for the legacy code. `wrap-ns` returns a traced version of each step in
`signup`, without changing the namespace. Line the traced steps up, with
`pass` or with `brigade` as before, and `wrap` the result so that each
user's steps are nested under one `signup/register` call.

The log then shows every user, every step and its arguments, and the
step's own log lines inside its call. A skipped step shows up inside the
call it belongs to, and both errors are still collected at the end.

<details>
<summary>Example</summary>

```clojure
(require '[bucket.wrap :refer [wrap wrap-ns]])

(def traced (wrap-ns 'signup))                          ; a traced version of each step in signup
```

Then `register`, in one of two ways. They do exactly the same, so pick one.

**Either** with `pass`:

```clojure
(def register
  (wrap {:fn-name "signup/register"}                    ; one traced call per user...
        (fn [user]                                      ; ...holding the traced steps
          (-> (b/grab user)
              (b/pass (:check-email traced))
              (b/pass (:check-age traced))
              (b/pass (:create-account traced))))))
```

**Or** with `brigade`:

```clojure
(def register
  (wrap {:fn-name "signup/register"}                    ; one traced call per user...
        (b/brigade (:check-email traced)                ; ...holding the traced steps
                   (:check-age traced)
                   (:create-account traced))))
```

Either way, register every user:

```clojure
(-> (b/gather-with register [ann bob cy dee])           ; register every user
    (spouts/spill))                        ; print what happened
```

```
... INFO    :--> signup/register
... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
... INFO    :    --> signup/check-email
... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
... INFO    :        email ok for Ann
... INFO    :        returning: {:name "Ann", :email "ann@example.com", :age 34}
... INFO    :    <-- signup/check-email (signup/register)
... INFO    :    --> signup/check-age
... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
... INFO    :        age ok for Ann
... INFO    :        returning: {:name "Ann", :email "ann@example.com", :age 34}
... INFO    :    <-- signup/check-age (signup/register)
... INFO    :    --> signup/create-account
... INFO    :        args: [{:name "Ann", :email "ann@example.com", :age 34}]
... INFO    :        creating account for Ann
... INFO    :        returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
... INFO    :    <-- signup/create-account (signup/register)
... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
... INFO    :<-- signup/register
... INFO    :--> signup/register
... INFO    :    args: [{:name "Bob", :age 40}]
... INFO    :    --> signup/check-email
... INFO    :        args: [{:name "Bob", :age 40}]
... INFO    :    <-- signup/check-email (signup/register)
... WARNING :    skipped pass signup/check-age: the bucket has 1 error
... WARNING :    skipped pass signup/create-account: the bucket has 1 error
... INFO    :<-- signup/register
... INFO    :--> signup/register
... INFO    :    args: [{:name "Cy", :email "cy@example.com", :age 15}]
... INFO    :    --> signup/check-email
... INFO    :        args: [{:name "Cy", :email "cy@example.com", :age 15}]
... INFO    :        email ok for Cy
... INFO    :        returning: {:name "Cy", :email "cy@example.com", :age 15}
... INFO    :    <-- signup/check-email (signup/register)
... INFO    :    --> signup/check-age
... INFO    :        args: [{:name "Cy", :email "cy@example.com", :age 15}]
... INFO    :    <-- signup/check-age (signup/register)
... WARNING :    skipped pass signup/create-account: the bucket has 1 error
... INFO    :<-- signup/register
... INFO    :--> signup/register
... INFO    :    args: [{:name "Dee", :email "dee@example.com", :age 52}]
... INFO    :    --> signup/check-email
... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
... INFO    :        email ok for Dee
... INFO    :        returning: {:name "Dee", :email "dee@example.com", :age 52}
... INFO    :    <-- signup/check-email (signup/register)
... INFO    :    --> signup/check-age
... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
... INFO    :        age ok for Dee
... INFO    :        returning: {:name "Dee", :email "dee@example.com", :age 52}
... INFO    :    <-- signup/check-age (signup/register)
... INFO    :    --> signup/create-account
... INFO    :        args: [{:name "Dee", :email "dee@example.com", :age 52}]
... INFO    :        creating account for Dee
... INFO    :        returning: {:name "Dee", :email "dee@example.com", :age 52, :active? true}
... INFO    :    <-- signup/create-account (signup/register)
... INFO    :    returning: {:name "Dee", :email "dee@example.com", :age 52, :active? true}
... INFO    :<-- signup/register
error 1/2 (reported): ExceptionInfo: no email for Bob
  from bucket: 01m9rpcqvcck6mfk9aqmd9t4r2
  ex-data: {:name "Bob"}
  stacktrace:
clojure.lang.ExceptionInfo: no email for Bob
{:name "Bob"}
 at signup$check_email.invokeStatic ...
...
error 2/2 (reported): ExceptionInfo: Cy is under 18
  from bucket: 01m9rpcqvf08e07mq1grttnnrp
  ex-data: {:name "Cy", :age 15}
  stacktrace:
clojure.lang.ExceptionInfo: Cy is under 18
{:name "Cy", :age 15}
 at signup$check_age.invokeStatic ...
...

=== Bucket Value ===
[{:name "Ann", :email "ann@example.com", :age 34, :active? true}
 nil
 nil
 {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
```

</details>

## The vocabulary

Bucket is a monad, but the API doesn't use monad words. If you know monads,
this table maps one to the other. If you don't, the right-hand column can
be ignored.

| Bucket | What it does | Monad term |
|---|---|---|
| `grab` | put a value in a bucket | `pure` / `return` |
| `pass` | run a step (value → bucket) on the bucket's value | `bind` (`>>=`) |
| `stir-in` | apply a plain function (value → value) to the value | `fmap` |
| `brigade` | line steps up into one step | Kleisli composition (`>=>`) |
| `consolidate` | flatten a bucket holding a bucket | `join` |
| `gather` | combine many buckets into one bucket of a vector | `sequence` |
| `gather-with` | run a step on many values and gather the results | `mapM` / `traverse` |
| `bucketize` | turn a function of values into a function of buckets | `liftM` |
| `recover` | handle a failure | `catchError` |
| `check` | fail the bucket when its value doesn't pass a predicate | |
| `spill`, `drain-*` | get things out | |
| `pour-in` | pour one bucket into another | |
| `wrap`, `fill` | call ordinary code and record the call | |

Unlike the textbook versions, `gather`, `gather-with` and `bucketize` look
at **every** input and collect all the errors, instead of stopping at the
first failure. When you want the textbook behaviour, pass
`:fail-fast? true`: they then stop at the first failure, exactly like the
plain monad, and `gather-with` doesn't run the step on the items after it.

<details>
<summary>Example</summary>

```clojure
(b/gather-with signup/register [ann bob cy dee])
;; registers all four: Ann and Dee succeed, and both errors are reported

(b/gather-with signup/register [ann bob cy dee] :fail-fast? true)
;; stops at Bob: the only error is "no email for Bob", the logs end with
;; Bob's skipped steps, and Cy and Dee are never registered
```

</details>

## When to use it

- **Pipelines that have to explain themselves.** Every step logs into the
  bucket, so when something goes wrong you have the whole story, not just a
  stack trace.
- **Batches.** Process every row, file or request and get all the failures
  back, not just the first one.
- **No exceptions escaping.** A step that throws, or returns the wrong
  thing, becomes an error in the bucket. You don't need a `try`/`catch`
  around every call.
- **Code you don't control.** `wrap` calls any plain function, logs its
  arguments and result, captures what it prints, and keeps secrets out of
  the logs.
- **Legacy code.** `trace!` and `fill` show what existing code calls and
  with which arguments, without changing it. Then you can replace it one
  piece at a time.
- **Scripts and jobs.** `spill` writes the logs, errors and result to the
  console or to files, and can end the process with a failing status.
- **Monitoring.** Logs, errors and traced calls export as JSON lines,
  Elastic Common Schema or OpenTelemetry.

## Install

[![Clojars Project](https://img.shields.io/clojars/v/io.github.stoating/bucket.svg)](https://clojars.org/io.github.stoating/bucket)

Bucket is on [Clojars](https://clojars.org/io.github.stoating/bucket) as
`io.github.stoating/bucket`, with its API docs on
[cljdoc](https://cljdoc.org/d/io.github.stoating/bucket). It is pre-1.0,
so the API may still change between versions. Every release is tagged in
this repository as `v<version>` and listed under
[Releases](https://github.com/stoating/bucket/releases), so you can read
the source and the changes of the version you use.

```clojure
;; deps.edn
{:deps {io.github.stoating/bucket {:mvn/version "0.2.0"}}}

;; Leiningen
[io.github.stoating/bucket "0.2.0"]
```

To only observe code with `trace!` and `fill`, put it in a `:dev` alias so
production doesn't depend on it.

The only runtime dependencies are Clojure, clj-ulid and cheshire.

### Babashka

Bucket also runs in [babashka](https://babashka.org), as a plain dependency
(no pod needed). Add it to `bb.edn`:

```clojure
{:deps {io.github.stoating/bucket {:mvn/version "0.2.0"}}}
```

One difference: babashka interprets the functions you define, so the JVM's
compiled class names aren't there to name them. A function defined with
`defn` is still named after its var (`my.ns/total`) in traces and skip
warnings, but anonymous and local functions are named `fn`. Pass `:fn-name`
to `wrap` or `bucketize` to choose a name.

## Agent skill

The `bucket` skill teaches a coding agent how to use the library in **your**
codebase. It surveys the code for places where buckets would help, shows
before-and-after runs of your own program, plans the change with you,
implements it in your style, and sets up tests and monitoring. It also
answers everyday API questions.

It is published in the [stoating/plugins](https://github.com/stoating/plugins)
marketplace:

```
# Claude Code
/plugin marketplace add stoating/plugins
/plugin install bucket@stoating

# GitHub Copilot CLI
copilot plugin marketplace add stoating/plugins
copilot plugin install bucket@stoating

# Codex CLI
codex plugin marketplace add stoating/plugins
codex plugin add bucket@stoating

# Gemini CLI (no marketplaces: installs the extension from its repository)
gemini extensions install https://github.com/stoating/clojure-bucket-skill
```

For other agents, copy `skills/bucket/` into the agent's skills directory.
The skill lives in [plugin/](plugin/README.md) and is mirrored to
[stoating/clojure-bucket-skill](https://github.com/stoating/clojure-bucket-skill),
which the marketplace points at.

## A tour

The examples continue with the users and the `signup` steps from
[Start with the code you have](#start-with-the-code-you-have), and these
aliases:

```clojure
(require '[bucket :as b]
         '[bucket.error :as error]
         '[bucket.log :as log]
         '[bucket.spouts :as spouts]
         '[bucket.wrap :refer [wrap wrap-ns]]
         '[bucket.log.secret :as secret])
```

### Steps and plain functions

There are two kinds of functions in a pipeline:

- A **step** takes a plain value and returns a bucket. It can log, and it
  can fail. Steps go into `pass`.
- A **plain function** takes a value and returns a value. It goes into
  `stir-in`, and if it throws, the bucket fails.

When a step fails, everything after it is skipped, and the log says which
steps never ran. Every function that works on one bucket takes it first and
its options last, so pipelines read top to bottom with `->`. Options are
keyword arguments, and an unknown one throws right away with a suggestion:
`grab: unknown option :nmae (:nmae -> did you mean :name?)`.

<details>
<summary>Example</summary>

```clojure
(defn greeting [user]                     ; a plain function
  (str "Welcome, " (:name user) "!"))

(-> (b/grab ann)                          ; a new bucket holding Ann
    (b/pass signup/check-email)           ; a step: its value, logs and errors go into this bucket
    (b/pass signup/check-age)
    (b/pass signup/create-account)
    (b/stir-in greeting)                  ; a plain function on the value
    (spouts/spill))          ; print the logs; return the value
;; => "Welcome, Ann!"
```

```
... INFO    :email ok for Ann
... INFO    :age ok for Ann
... INFO    :creating account for Ann

=== Bucket Value ===
"Welcome, Ann!"
```

The same with Bob, who has no email:

```clojure
(-> (signup/register bob)
    (b/stir-in greeting)
    (spouts/spill))
;; => nil
```

```
... WARNING :skipped pass signup/check-age: the bucket has 1 error
... WARNING :skipped pass signup/create-account: the bucket has 1 error
... WARNING :skipped stir-in user/greeting: the bucket has 1 error
error 1/1 (reported): ExceptionInfo: no email for Bob
  ex-data: {:name "Bob"}
  stacktrace:
clojure.lang.ExceptionInfo: no email for Bob
{:name "Bob"}
 at signup$check_email.invokeStatic ...
...

=== Bucket Value ===
nil
```

</details>

### Calling code you don't control

`wrap` calls an ordinary function, such as a client library, and returns a
bucket. It traces the call, logs the arguments and the result, captures
what the function prints, and turns an exception into an error. A value
marked secret is logged as `<redacted>` and reaches the function still
marked, so nothing can leak; a function that needs the text asks for it
with `{:unmark-args :auto}` (see [Secrets](docs/secrets.md)).

`wrap-ns` does the same for every public function of a namespace and
returns the wrapped functions in a map. The namespace itself doesn't change,
so the code already calling it keeps working.

<details>
<summary>Example</summary>

Saving Ann's password after she signs up:

```clojure
(defn save-password [email password]
  (println "hashing password for" email)
  (when (< (count password) 8)
    (throw (ex-info "password too short" {:email email})))
  {:email email :saved? true})

(def password (secret/mark "correct horse battery"))

(-> (signup/register ann)
    (b/pass (fn [user] (wrap {:unmark-args :auto} save-password (:email user) password)))   ; a wrapped call as a step; it needs the password's text
    (spouts/spill))
```

```
... INFO    :email ok for Ann
... INFO    :age ok for Ann
... INFO    :creating account for Ann
... INFO    :--> user/save-password
... INFO    :    args: ["ann@example.com" <redacted>]
... INFO    :    hashing password for ann@example.com
... INFO    :    returning: {:email "ann@example.com", :saved? true}
... INFO    :<-- user/save-password

=== Bucket Value ===
{:email "ann@example.com", :saved? true}
```

The legacy functions as steps, with `wrap-ns`:

```clojure
(def legacy-steps (wrap-ns 'legacy.signup))

(-> (b/grab ann)
    (b/pass (:check-email legacy-steps))
    (b/pass (:create-account legacy-steps))
    (spouts/spill))
;; => Ann with :active? true, with a --> / <-- trace of both calls
```

</details>

### Replacing legacy code piece by piece

`wrap` changes what a function returns, so it can't go inside code that
expects the original. To look inside such code, trace it and call it
through `fill`, as in [Leave the old code alone and watch it](#leave-the-old-code-alone-and-watch-it).

`(partial b/fill f)` is a step, so legacy code can sit in the middle of a
new pipeline. Rewrite one function at a time, and keep a trace of the parts
that are still old.

<details>
<summary>Example</summary>

The checks are new; creating the account is still the legacy code:

```clojure
(b/trace! 'legacy.signup)

(def register (b/brigade signup/check-email                                ; new code
                         signup/check-age
                         (partial b/fill legacy.signup/create-account)))   ; the old code, traced

(register ann)
;; => a bucket holding Ann, active, with these logs:
;;   email ok for Ann
;;   age ok for Ann
;;   --> legacy.signup/create-account
;;       args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;       creating account for Ann
;;       returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   <-- legacy.signup/create-account
```

</details>

### Recovering from a failure

`recover` gets the errors of a failed bucket and returns a bucket to use
instead, such as a cached value or a default. The log keeps a record of what
was recovered from, so the fallback doesn't hide the problem.

Every error says where it came from in its `:kind`: `:reported` when your
code put it in the bucket, `:thrown` when bucket caught an exception,
`:invalid` when a value failed validation (see
[Checking values](#checking-values)), and `:misuse` when bucket was called
wrongly (a step that forgot to `grab`, say).
`:when` limits `recover` to the errors you expect, so a fallback for an
outage doesn't also hide a bug.

<details>
<summary>Example</summary>

Falling back to the free plan when the plans service is down:

```clojure
(defn fetch-plan [user]
  (b/grab nil :errors [(ex-info "plans service timed out" {:status 504})]))

(-> (fetch-plan ann)
    (b/recover (fn [errors] (b/grab {:plan :free}))    ; fall back to the free plan
               :when error/reported?)                  ; only for failures fetch-plan reported
    (spouts/spill))
;; => {:plan :free}
```

```
... INFO    :recovered from 1 error: ExceptionInfo: plans service timed out

=== Bucket Value ===
{:plan :free}
```

</details>

### Checking values

`check` tests the value with a predicate: a value that passes leaves the
bucket as it was, one that doesn't fails it with an `:invalid` error. Any
predicate works, so the rules can be plain functions or come from a
validation library: malli, clojure.spec, or whatever you use, with its
explainer as `:explain`. Bucket depends on none of them.

`recover`'s `:when error/invalid?` then handles bad input without hiding
bugs or outages. Code that reports bad input by throwing can say so with
`:bucket.error/invalid true` in the exception's ex-data; any other caught
exception, a validation library's included, stays `:thrown`.

<details>
<summary>Example</summary>

```clojure
(defn adult? [user]
  (>= (:age user) 18))

(-> (b/grab cy)
    (b/check adult? :message "must be 18 or older")   ; Cy is 15: failed
    (b/pass signup/create-account)                    ; skipped
    (spouts/spill))
;; => nil
```

```
... WARNING :skipped pass signup/create-account: the bucket has 1 error
error 1/1 (invalid): must be 18 or older

=== Bucket Value ===
nil
```

With malli: `(b/check bucket (m/validator User) :explain (m/explainer User))`.

</details>

### Scripts and scheduled jobs

At the end of a script, `spill` prints what happened and, given `:file`
parts, writes them to files, so a cron job or CI run leaves a record. With `:error-exit 1`, a failed
bucket ends the process with status 1, so the scheduler sees the failure.

<details>
<summary>Example</summary>

```clojure
(defn -main [& paths]
  (-> (b/gather-with signup/register (read-users paths))   ; read-users: your own loader
      (spouts/spill :file {:parts [:logs :errors :value] :path (spouts/path :dir "out/signups" :name "nightly")}
                    :error-exit 1)))
;; out/signups/<timestamp>-nightly-logs.jsonl     the logs
;; out/signups/<timestamp>-nightly-errors.jsonl   the errors, when there are any
;; out/signups/<timestamp>-nightly-value.edn      the result
```

</details>

### Sending it to your monitoring

`:format` writes the logs and errors as structured records instead of
text: JSON lines, the Elastic Common Schema (`:ecs`) or an OpenTelemetry
logs document (`:otel`). A bucket is one trace: its id becomes the trace id,
and each call that `wrap` or `fill` recorded becomes a span, which
spill's `:traces` part writes as OpenTelemetry spans. See
[docs/export.md](docs/export.md).

<details>
<summary>Example</summary>

```clojure
(-> (signup/register bob)
    (spouts/spill :stdout {:parts [:logs :errors] :format :json-lines}))
```

```
{"time":"2026-12-13T21:54:24.264Z","level":"warning","message":"skipped pass signup/check-age: the bucket has 1 error","depth":0,"bucket_id":"01m9rpcqw8j6j54t40nm7723cp","trace_id":"01a271665f8891a4526880ad0e710d96","span_id":"6aab8e59ba57338b"}
{"time":"2026-12-13T21:54:24.264Z","level":"warning","message":"skipped pass signup/create-account: the bucket has 1 error","depth":0,"bucket_id":"01m9rpcqw8j6j54t40nm7723cp","trace_id":"01a271665f8891a4526880ad0e710d96","span_id":"6aab8e59ba57338b"}
{"time":"2026-12-13T21:54:24.292Z","level":"error","message":"ExceptionInfo: no email for Bob","bucket_id":"01m9rpcqw8j6j54t40nm7723cp","trace_id":"01a271665f8891a4526880ad0e710d96","span_id":"6aab8e59ba57338b","error":{"kind":"reported","type":"clojure.lang.ExceptionInfo","message":"no email for Bob","stack_trace":"clojure.lang.ExceptionInfo: no email for Bob\n{:name \"Bob\"}\n at signup$check_email.invokeStatic ...","ex_data":"{:name \"Bob\"}"}}
```

</details>

## Documentation

Every function has its own page in [docs/](docs/README.md). A page explains
what the function does inside, shows the monad operation it's built on, and
takes legacy code from before to after, with the full output of every
example. The pages are run and checked against that output, so they stay
true.

- **The basics**: [the bucket](docs/the-bucket.md),
  [logging](docs/logging.md), [secrets](docs/secrets.md)
- **Making and checking buckets**: [`grab`](docs/grab.md),
  [`fail`](docs/fail.md), [`failed?`](docs/failed.md),
  [`bucket?`](docs/is-bucket.md)
- **Running steps**: [`pass`](docs/pass.md), [`stir-in`](docs/stir-in.md),
  [`brigade`](docs/brigade.md), [`consolidate`](docs/consolidate.md),
  [`bucketize`](docs/bucketize.md), [`recover`](docs/recover.md),
  [`check`](docs/check.md)
- **Many buckets**: [`gather`](docs/gather.md),
  [`gather-with`](docs/gather-with.md), [`pour-in`](docs/pour-in.md)
- **Getting things out**: [`spill`](docs/spill.md),
  [`drain-*`](docs/drains.md), [`print`](docs/print.md),
  [`serialize-bucket`](docs/serialize-bucket.md),
  [exporting](docs/export.md), [`summarize`](docs/summarize.md),
  [`log-metrics`](docs/log-metrics.md),
  [`collect-errors`](docs/collect-errors.md),
  [`collect-logs`](docs/collect-logs.md)
- **Calling and tracing existing code**: [`wrap`](docs/wrap.md),
  [`wrap-ns`](docs/wrap-ns.md), [`fill`](docs/fill.md),
  [`trace!`](docs/trace-vars.md), [`with-tracing`](docs/with-tracing.md),
  [instrumenting a file](docs/instrumenting-a-file.md)

## Developing bucket

Work in the [devenv](https://devenv.sh) shell (`devenv shell`): it provides
every tool at the version in `devenv.lock`, on Linux, macOS and Windows
through WSL.

```bash
clojure -M:test              # the test suite
clojure -M docs/check.clj    # run every docs/ page and compare its output
clojure -M:nrepl             # an nREPL with CIDER middleware
bb test:lib                  # the test suite again, under babashka
bb test:bb                   # the tests of the babashka scripts in bb/test
clojure -T:build jar         # build target/bucket-<version>.jar
```

Tests that only the JVM can run (its own errors, names of compiled classes)
live in `*_jvm_test.clj` files, which `bb test:lib` skips.

GitHub runs the same checks on every push to `main` and every pull request
(the [Test workflow](.github/workflows/test.yml)): both test suites, the
babashka scripts' tests, the docs pages and lint, as listed in
[.github/flow/checks.edn](.github/flow/checks.edn) and run by
[flow-bucket](https://github.com/stoating/flow-bucket)'s checks flow.

Coding agents can evaluate code in that REPL through
[clojure-mcp](https://github.com/bhauman/clojure-mcp). Choose the ones you
use in your own `devenv.local.nix` (not committed), copied from
`devenv.local.nix.example`. On entering the shell, devenv installs those
agents at the version in `devenv.lock` and runs `agent-config` for them,
which writes each one's clojure-mcp config (none is committed). You can also
run it yourself, as `agent-config gemini`.

<details>
<summary>Example</summary>

```bash
cp devenv.local.nix.example devenv.local.nix   # then edit: agents = [ "claude" "codex" ];
```

| Agent | Config written | First run |
|---|---|---|
| Claude Code | `.mcp.json` | approve the project's MCP server |
| GitHub Copilot CLI | `.mcp.json` | trust the folder |
| Codex | `.codex/config.toml` | trust the project |
| Gemini CLI | `.gemini/settings.json` | trust the folder, if folder trust is on |

</details>

Contributors, human or agent, should read [AGENTS.md](AGENTS.md): it has
the layout rules, the behaviour that must not change, and the code style.

<details>
<summary>Repository layout</summary>

```
bucket/
├── .github/workflows/      CI: the tests (test.yml), and mirroring the skill (sync-skill.yml)
├── .github/flow/           what CI runs, for flow-bucket's flows: checks.edn, sync-skill.edn
├── src/
│   ├── monad.clj           a plain monad, apart from bucket: the Monad protocol (pure, bind) and derived ops
│   ├── monad/              MonadError, MonadWriter, and instrument (instrument, traced, instrument-ns)
│   ├── bucket.clj          the main API: grab, pass, stir-in, gather, recover, fill, ...
│   ├── bucket/             each top-level file is the front door to the directory of the same name
│   │   ├── opts.clj              keyword options, checked
│   │   ├── monad.clj  monad/     the Bucket monad's operations; below: running steps, combining, recover, check
│   │   ├── core/                 the Bucket type, option checks, combining strategies
│   │   ├── error.clj  error/     error entries and kinds, printing, handle
│   │   ├── export.clj export/    JSON lines, ECS, OpenTelemetry logs and spans
│   │   ├── log.clj    log/       log entries, filters, size limits, printing, secrets
│   │   ├── meta.clj              meta printing
│   │   ├── record.clj record/    recording functions: what wrap and fill keep of each call
│   │   ├── spouts.clj spouts/    spill, pour-in, drain-*, serialize, summarize
│   │   ├── wrap.clj   wrap/      wrap, wrap-ns, trace!, fill; below: recording a call's entries
│   │   └── util/                 formatting, output modes, JSON
├── test/                   mirrors src/
├── docs/                   a checked page per function
├── bb/                     babashka scripts for developers
│   ├── src/                agent-config, lib-tests
│   └── test/               their tests
├── plugin/                 the bucket agent skill
├── build.clj               jar and Clojars deploy (clojure -T:build)
└── deps.edn
```

</details>

Issues and pull requests are welcome.

## License

MIT. See [LICENSE](LICENSE). Copyright (c) 2025 stoating.
