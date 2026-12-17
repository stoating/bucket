# `drain-value`, `drain-errors`, `drain-logs`, `drain-meta`, `drain-id`, `drain-name`, `drain-timestamp`

The drains take one part out of a bucket, without printing anything. They
are how bucket code hands a plain value back to code that doesn't know
about buckets.

## What this page calls

- `legacy/register-all`: existing code. It registers every user and
  returns them, and throws at the first user without an email or under 18.
- `signup/register`: a step written for bucket that checks a user and
  creates their account.
- `b/gather-with`: runs a step over a batch, into one bucket (see
  [`gather-with`](gather-with.md)).
- the drains: the functions this page is about.
- `clojure.pprint/pprint`: prints a drained part in full.

## Signature and options

```clojure no-run
(spouts/drain-value bucket)      ; :value
(spouts/drain-errors bucket)     ; :errors, a vector of entry maps
(spouts/drain-logs bucket)       ; :logs, a vector of entry maps
(spouts/drain-meta bucket)       ; :meta
(spouts/drain-id bucket)         ; :id, a ULID string
(spouts/drain-name bucket)       ; :name, or nil
(spouts/drain-timestamp bucket)  ; creation time from the id, epoch millis
```

The drains take only the bucket, and no options.

## How the drains work

Each one reads a key of the bucket map; `drain-timestamp` decodes the time
stored in the id. They exist so that code says what it takes out of a
bucket, instead of reaching into the map.

Here is everything a bucket holds, part by part:

```clojure
(def registered (signup/register ann))  ;; a bucket: Ann, registered

(spouts/drain-value registered)  ;; its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}

(clojure.pprint/pprint (spouts/drain-logs registered))  ;; its log entries
;; prints:
;;   [{:depth 0,
;;     :time ...,
;;     :level :info,
;;     :value "email ok for Ann"}
;;    {:depth 0, :time ..., :level :info, :value "age ok for Ann"}
;;    {:depth 0,
;;     :time ...,
;;     :level :info,
;;     :value "creating account for Ann"}]

(->> (signup/register bob)                          ;; a failed bucket
     spouts/drain-errors                            ;; its error entries
     (map (fn [error] (dissoc error :exception))))  ;; each without its exception, which prints at length
;; => ({:kind :reported, :message "no email for Bob"})

(spouts/drain-meta registered)  ;; its meta
;; => {}

(spouts/drain-id registered)  ;; its id
;; => "..."

(spouts/drain-name (b/grab 1 :name "signup-7"))  ;; the name of a named bucket
;; => "signup-7"
```

The id is a 26-character [ULID](https://github.com/ulid/spec), different
every time, and `drain-timestamp` reads the creation time out of it.

A log entry holds the text (`:value`), its `:level`, its `:time` in epoch
milliseconds, and its `:depth`, the nesting level (printing indents each
level by 4 spaces, or the log function's `:spacing`). An error entry holds its `:kind`, a
`:message`, and an `:exception` or `:data` when there is one.

## Before: the legacy code

Legacy callers expect a vector of users, or an exception:

```clojure
(legacy/register-all [ann dee])
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
;;   email ok for Dee
;;   age ok for Dee
;;   creating account for Dee

(legacy/register-all [ann bob cy])
;; throws: ExceptionInfo: no email for Bob
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
```

## After: with the drains

New code registers the users with buckets and gives the legacy callers
what they expect: drain the value on success, turn the errors into an
exception on failure (`sign-up-failure` builds it):

```clojure
(defn sign-up-failure
  "The exception legacy callers expect: every error's message in one line."
  [failed]
  (let [errors (spouts/drain-errors failed)                          ;; the error entries
        messages (map :message errors)]
    (ex-info (str "sign-up failed: " (str/join ", " messages))
             {:errors errors})))

(defn register-for-legacy-callers [users]
  (let [registered (b/gather-with signup/register users)]  ;; one bucket for the whole batch
    (if (b/failed? registered)                             ;; any errors?
      (throw (sign-up-failure registered))                 ;; yes: throw, as legacy callers expect
      (spouts/drain-value registered))))                   ;; no: the users, a plain vector

(register-for-legacy-callers [ann dee])
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]

(register-for-legacy-callers [ann bob cy])
;; throws: ExceptionInfo: sign-up failed: no email for Bob, Cy is under 18
```

Unlike the legacy code, the exception lists every problem, not just the
first.

## See also

[`spill`](spill.md) prints as it drains ·
[`collect-errors`](collect-errors.md) · [index](README.md)
