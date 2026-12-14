# `grab`

`grab` puts a value in a fresh bucket. It is how every bucket starts, and
how a step returns its result.

## What this page calls

- `legacy/check-email`: existing code. It returns the user when they have
  an email, and throws when they don't.
- `b/grab`: the function this page is about.
- `log/info`: adds an `:info` line to a bucket's logs.
- `b/print`: prints the whole bucket, every key (see [`print`](print.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/grab)                    ; an empty bucket, value nil
(b/grab value & options)    ; a bucket holding value
```

The first argument is always the value, so `(b/grab :meta)` holds `:meta`.
Options come after the value, in pairs:

| Option | Default | What it does |
|---|---|---|
| `:logs` | `[]` | The bucket's log entries. |
| `:errors` | `[]` | The bucket's errors: each an exception, a message string, a map or nil. Any error makes the bucket failed. |
| `:meta` | `{}` | The bucket's metadata, a map. |
| `:name` | none | The bucket's name, a string. Without it the bucket has no `:name` key. |

## How `grab` works

`grab` builds a plain map:

1. a fresh `:id`, a [ULID](https://github.com/ulid/spec): unique, and
   sortable by creation time;
2. the `:value` you gave (the first argument is always the value, so
   `(b/grab :meta)` holds the keyword `:meta`);
3. `:logs` and `:errors`, empty unless given. An error may be a string, an
   exception or a map; each becomes an entry like
   `{:kind :reported :message "..."}`. Any error at all marks the bucket
   failed;
4. `:meta`, a map for your own data (default `{}`), and `:name` only when
   you give one.

`grab` runs no code of yours, so it catches nothing. Options are checked
right away: a misspelled one throws, with a suggestion.

## The monad underneath

`grab` is the monad operation **pure** (also called return): put a plain
value in the monad, with nothing else. The generic version is `monad/pure`
on the bare Bucket instance:

```clojure
(-> (monad/pure bucket-monad/instance ann)  ;; pure: a new bucket holding Ann
    (b/print :out :stdout))                 ;; print every key of the bucket
;; prints:
;;   === Bucket ===
;;   {:id "...",
;;    :meta {},
;;    :value {:name "Ann", :email "ann@example.com", :age 34},
;;    :logs [],
;;    :errors []}

(-> (b/grab ann)             ;; grab: a new bucket holding Ann
    (b/print :out :stdout))  ;; print every key of the bucket
;; prints:
;;   === Bucket ===
;;   {:id "...",
;;    :meta {},
;;    :value {:name "Ann", :email "ann@example.com", :age 34},
;;    :logs [],
;;    :errors []}
```

The two make the same bucket. Bucket ideas that are not part of pure:
- **Options.** `grab` can start a bucket with logs, errors, meta and a
  name. Pure only ever takes the value.
- **An id.** Every bucket gets a fresh one, so two `grab`s of the same
  value are not `=`. The monad laws hold for buckets compared without
  their `:id`.

## Before: the legacy code

```clojure
(legacy/check-email ann)
;; => {:name "Ann", :email "ann@example.com", :age 34}
```

The result is just a map. Nothing records where it came from or what
happened while it was made.

## After: with `grab`

Grab the result at the point where new code starts using it, and give it a
name and some meta to travel with it:

```clojure
(-> (legacy/check-email ann)                         ;; the legacy result, a plain map
    (b/grab :name "signup" :meta {:source :legacy})  ;; a new bucket holding it, with a name and meta
    (b/print :out :stdout))                          ;; print every key of the bucket
;; prints:
;;   === Bucket ===
;;   {:id "...",
;;    :meta {:source :legacy},
;;    :value {:name "Ann", :email "ann@example.com", :age 34},
;;    :logs [],
;;    :errors [],
;;    :name "signup"}
```

`grab` doesn't protect the call inside it: the legacy function runs before
`grab` does, so its exception escapes:

```clojure
(b/grab (legacy/check-email bob))  ;; check-email throws before grab is called
;; throws: ExceptionInfo: no email for Bob
```

To turn a throw into an error, call the legacy function through
[`wrap`](wrap.md), [`bucketize`](bucketize.md) or [`fill`](fill.md).

## In code written for bucket

A step returns its result with `grab`: the value with a log line when it
worked, `nil` with an error when it didn't. This is how `signup/check-email`
is written. Here is one more check in the same style:

```clojure
(defn check-name [{:keys [name] :as user}]
  (if (seq name)
    (-> (b/grab user)                                ;; worked: a new bucket holding the user
        (log/info (str "name ok for " name)))        ;; with a log line saying what was checked
    (b/grab nil :errors ["the user has no name"])))  ;; didn't: a new failed bucket, value nil

(-> (check-name ann)              ;; the step's bucket
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34}
;; prints:
;;   ... INFO    :name ok for Ann
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34}

(-> (check-name {:email "nobody@example.com" :age 20})  ;; the step's bucket, failed
    (spouts/spill :out :stdout))                        ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (reported): the user has no name
;;   === Bucket Value ===
;;   nil
```

## See also

[`fail`](fail.md) adds errors to a bucket you already have ·
[`pass`](pass.md) runs the next step · [index](README.md)
