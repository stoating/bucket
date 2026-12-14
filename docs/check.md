# `check`

`check` tests the value in a bucket with a predicate. A value that passes
leaves the bucket as it was; one that doesn't fails the bucket with an
`:invalid` error. Any predicate works, so the rules can come from plain
functions, malli, clojure.spec or any other validation library.

## What this page calls

- `legacy/register`: existing code. It checks a user and creates their
  account, printing what it does, and throws when a check fails.
- `signup/create-account`: a step written for bucket.
- `b/check`: the function this page is about.
- `b/pass`: runs a step on the value (see [`pass`](pass.md)).
- `b/recover`: handles a failure (see [`recover`](recover.md)).
- `error/invalid?`: true for an error entry whose `:kind` is `:invalid`.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/check bucket valid? & options)   ; => the bucket, or the bucket failed with an :invalid error
```

`valid?` is any predicate on the value. Options come after it, in pairs:

| Option | Default | What it does |
|---|---|---|
| `:message` | `"check failed: <name of valid?>"` | The `:message` of the error entry made when `valid?` rejects the value. |
| `:explain` | none | A function of the value saying why it is invalid, such as `(m/explainer Schema)`; its result becomes the entry's `:data`. |
| `:log-skip?` | `true` | Log a `:warning` when the check is skipped because the bucket already failed. |

## How `check` works

1. **Failed already?** The check is skipped and a `:warning` says so, like
   any step (`:log-skip? false` skips quietly).
2. **Call `(valid? value)`.** A truthy result returns the bucket unchanged:
   same id, value, logs and meta.
3. **Otherwise the bucket fails.** Its value becomes `nil` and one error
   entry is added: `:kind :invalid`, the `:message` option (default
   `check failed: <the predicate's name>`), and as `:data` whatever
   `(explain value)` returns when `:explain` is given.
4. If `valid?` or `explain` throws, the bucket fails with that exception
   instead (a `:thrown` error): a broken rule is a bug, not invalid data.

The `:invalid` kind is what sets a rejected value apart from the other
failures, so `recover`'s `:when error/invalid?` can handle bad input without
hiding exceptions. An exception your code marks as invalid data is recorded
as `:invalid` too (see below).

`check` is not a monad operation: it is a `pass` whose step either keeps
the value or fails, with the rule's name in the message.

## Before: the legacy code

The legacy code checks users by throwing, so the rules are buried in the
functions that use them and the caller only gets an exception:

```clojure
(legacy/register cy)
;; throws: ExceptionInfo: Cy is under 18
```

## After: with `check`

The rules become predicates, and each check says what it requires:

```clojure
(defn adult? [user]
  (>= (:age user) 18))

(defn has-email? [user]
  (some? (:email user)))

(defn age-details [user]
  (select-keys user [:name :age]))

(-> (b/grab cy)                                  ;; a new bucket holding Cy
    (b/check has-email?)                         ;; Cy has an email: the same bucket, unchanged
    (b/check adult?                              ;; Cy is 15: the same bucket, failed with an :invalid error
             :message "must be 18 or older"      ;; the error's message
             :explain age-details)               ;; and its data
    (b/pass signup/create-account)               ;; failed, so skipped (and logged)
    (spouts/spill :out :stdout))                 ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... WARNING :skipped pass signup/create-account: the bucket has 1 error
;;   error 1/1 (invalid): must be 18 or older
;;     data: {:name "Cy", :age 15}
;;   === Bucket Value ===
;;   nil
```

Without `:message`, the error names the predicate:

```clojure
(-> (b/grab bob)                  ;; a new bucket holding Bob, who has no email
    (b/check has-email?)          ;; the same bucket, failed
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (invalid): check failed: ...has-email?
;;   === Bucket Value ===
;;   nil
```

## With a validation library

`check` takes any predicate, and `:explain` any function, so a library's
validator and explainer plug straight in. With clojure.spec:

```clojure
(require '[clojure.spec.alpha :as s])

(s/def ::age (s/and int? (fn [age] (>= age 18))))
(s/def ::email string?)
(s/def ::user (s/keys :req-un [::email ::age]))

(defn spec-problems [user]
  (->> (s/explain-data ::user user)
       ::s/problems
       (map :path)))

(-> (b/grab cy)                                  ;; a new bucket holding Cy
    (b/check (partial s/valid? ::user)           ;; Cy is 15: the same bucket, failed
             :message "not a valid user"
             :explain spec-problems)             ;; the error's data: the paths that failed
    (spouts/spill :out :stdout))                 ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (invalid): not a valid user
;;     data: ([:age])
;;   === Bucket Value ===
;;   nil
```

With malli, the same shape:

```clojure no-run
(require '[malli.core :as m])

(def User [:map [:email :string] [:age [:int {:min 18}]]])

(b/check bucket (m/validator User) :message "not a valid user" :explain (m/explainer User))
```

### Marking an exception as invalid data

Code that reports bad input by throwing can say so: an exception whose
ex-data has `:bucket.error/invalid true` (or one wrapping such an exception)
is recorded as `:invalid` wherever bucket catches it, in a step, `wrap`,
`fill` or `bucketize`:

```clojure
(defn plan-price [plan]
  (or (get {"gold" 20 "silver" 10} plan)
      (throw (ex-info (str "no plan called " plan) {:bucket.error/invalid true :plan plan}))))

(-> (b/grab "platinum")                              ;; a new bucket holding "platinum"
    (b/pass (fn [plan] (b/grab (plan-price plan))))  ;; plan-price throws a marked exception: failed with an :invalid error
    (b/recover (fn [_errors] (b/grab 0))             ;; invalid input: pour 0 in instead
               :when error/invalid?)                 ;; any other error would leave it failed
    (spouts/spill :out :stdout))                     ;; print the bucket; return its value
;; => 0
;; prints:
;;   ... INFO    :recovered from 1 error: ExceptionInfo: no plan called platinum
;;   === Bucket Value ===
;;   0
```

Exceptions that validation libraries throw on their own (malli or
clojure.spec instrumentation, `m/coerce`, `s/assert`) stay `:thrown`.
Instrumentation checks calls between your own functions, so when it fails
the caller usually has a bug, and treating that as bad input would hide it.
To treat a library's rejection as bad input, validate with `check` at the
boundary, or catch it and rethrow it marked.

## See also

[`recover`](recover.md) · [`fail`](fail.md) · [The bucket](the-bucket.md) ·
[index](README.md)
