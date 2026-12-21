# `fail`

`fail` marks a bucket you already have as failed: it adds errors and sets
the value to `nil`, keeping everything else.

## What this page calls

- `legacy/register`: existing code. It checks a user, creates their
  account and returns the user, printing what it does.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `b/fail`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/fail bucket & errors)   ; => the bucket, failed, with value nil
```

No options. Each error may be an exception, a message string, a map or
nil; they are appended to the bucket's errors. With no errors, `fail`
adds one without a message, as for `nil`, so the bucket is always failed.

## How `fail` works

1. Each error is turned into an error entry: a string becomes
   `{:message "..."}`, an exception keeps the exception and its message, a
   map is kept as it is (it should have a `:message`).
2. The entries are added after the bucket's existing errors.
3. `:value` is set to `nil`: a failed bucket has no result.
4. The `:id`, `:name`, `:logs` and `:meta` stay as they were, so the record
   of what happened before the failure is kept.

[`grab`](grab.md) with `:errors` makes a new failed bucket instead.

## Before: the legacy code

The legacy code registers any adult with an email. A new rule says users
over 50 need a second check, and the old code doesn't know about it:

```clojure
(legacy/register dee)
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   email ok for Dee
;;   age ok for Dee
;;   creating account for Dee
```

## After: with `fail`

Call the legacy code through `wrap`, then fail the bucket when the rule is
broken:

```clojure
(defn needs-second-check [bucket]
  (if (> (:age (:value bucket)) 50)
    (b/fail bucket {:message "users over 50 need a second check"  ;; the same bucket, failed: value nil
                   :data {:name (:name (:value bucket))}})        ;; the error keeps the name as data
    bucket))                                                      ;; 50 or under: unchanged

(-> (wrap legacy/register dee)    ;; call register: a new bucket with the result and trace
    needs-second-check            ;; over 50: failed
    (spouts/spill))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :    email ok for Dee
;;   ... INFO    :    age ok for Dee
;;   ... INFO    :    creating account for Dee
;;   ... INFO    :    returning: {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;;   ... INFO    :<-- legacy.signup/register
;;   error 1/1 (reported): users over 50 need a second check
;;   data: {:name "Dee"}
;;   === Bucket Value ===
;;   nil
```

The trace of the legacy call is still there, followed by the new error with
its data. The value is gone, so nothing later in the chain uses a user
who wasn't checked. A younger user passes through unchanged:

```clojure
(-> (wrap legacy/register ann)    ;; call register: a new bucket with the result and trace
    needs-second-check            ;; 50 or under: unchanged
    (spouts/spill))  ;; print the bucket; return its value
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :<-- legacy.signup/register
;;   === Bucket Value ===
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}
```

## In code written for bucket

Inside a step, `fail` reads well when you are already holding the bucket
you are building:

```clojure
(defn second-check [user]
  (cond-> (b/grab user)                                                ;; a new bucket holding the user
    (> (:age user) 50) (b/fail "users over 50 need a second check")))  ;; over 50: the same bucket, failed

(-> (signup/register dee)         ;; a bucket: Dee, checked and registered
    (b/pass second-check)         ;; run second-check on the contents; pour its error into this bucket
    (spouts/spill))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :email ok for Dee
;;   ... INFO    :age ok for Dee
;;   ... INFO    :creating account for Dee
;;   error 1/1 (reported): users over 50 need a second check
;;   === Bucket Value ===
;;   nil
```

## See also

[`grab`](grab.md) · [`failed?`](failed.md) · [`recover`](recover.md) ·
[index](README.md)
