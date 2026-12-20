# `recover`

`recover` handles a failed bucket: it is the `catch` of a bucket chain.
You give it a function that looks at the errors and returns the bucket to
carry on with.

## What this page calls

- `legacy/register-all`: existing code. It registers every user, printing
  each account it creates, and throws at the first user without an email
  or under 18.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `signup/check-email`, `signup/create-account`: steps written for bucket.
- `b/recover`: the function this page is about.
- `error/reported?`: true for an error entry your code reported (its
  `:kind` is `:reported`), as opposed to a thrown exception or a misuse of
  bucket.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/recover bucket handler & options)   ; => the bucket, or handler's bucket in place of its failure
```

`handler` takes the vector of errors and returns a bucket. A bucket
without errors is returned unchanged. Options come after the handler, in
pairs:

| Option | Default | What it does |
|---|---|---|
| `:meta-fn` | `merge` | How the bucket's meta and the handler's bucket's combine: a function called with the metas in order, returning the combined meta. `merge` lets later metas win; `(fn [m & _] m)` keeps the first. |
| `:recover-if` | `(constantly true)`: any error | A predicate on one error entry, such as `error/reported?`, `error/thrown?`, `error/invalid?` or `error/misuse?`. The handler is only called when it accepts every error; otherwise the bucket stays failed. |

## How `recover` works

1. **No errors?** The bucket is returned untouched; `handler` isn't called.
2. **Check `:recover-if`.** With `:recover-if pred`, the handler is only called when
   `pred` accepts every error entry. If any error doesn't match, the bucket
   is returned as it is, still failed. Without `:recover-if`, every error is
   recovered from.
3. **Call `(handler errors)`** with the bucket's errors vector, with a
   safety net.
4. **Replace the failure** with the bucket the handler returned: its value
   and errors are taken (a successful bucket clears the errors, a failed
   one replaces them), and its logs are added. When the result is a
   success, an `:info` line records what was recovered from:
   `recovered from 1 error: ...`. The id, name and earlier logs are kept.
5. If the handler or the `:recover-if` predicate throws, or the handler returns
   something that isn't a bucket, the original errors are kept and that
   problem is added to them.

`recover` is not a monad operation: it is `catchError` from MonadError,
the part that says what to do with a failure.

## Before: the legacy code

The legacy way to recover is `try`/`catch`. It works, but it hides what
happened:

```clojure
(defn register-or-none [users]
  (try
    (legacy/register-all users)
    (catch Exception _
      [])))

(register-or-none [ann bob])
;; => []
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
```

The caller gets `[]` and can't tell an empty batch from a broken one, or
that Ann's account was created before the batch failed.

## After: with `recover`

```clojure
(-> (wrap legacy/register-all [ann bob])    ;; call register-all: a failed bucket with the trace
    (b/recover (fn [_errors] (b/grab [])))  ;; failed: pour the handler's bucket ([]) in instead; log what it recovered from
    (spouts/spill))            ;; print the bucket; return its value
;; => []
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;   {:name "Bob", :age 40}]]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/register-all
;;   ... INFO    :recovered from 1 error: ExceptionInfo: no email for Bob
;;   === Bucket Value ===
;;   []
```

The value is the same `[]`, but the bucket still tells the story: the
trace up to the exception, then the line saying what was recovered from.

Recovering from everything hides failures you didn't expect. `:recover-if`
picks the errors to recover from; any other error leaves the bucket failed:

```clojure
(defn under-age? [error]
  (str/ends-with? (:message error) "is under 18"))

(defn register-adults-or-none [users]
  (-> (wrap legacy/register-all users)       ;; call register-all: a new bucket with the result and trace
      (b/recover (fn [_errors] (b/grab []))  ;; failed on a user under 18: pour [] in instead
                 :recover-if under-age?)))         ;; any other error: the bucket stays failed

(-> (register-adults-or-none [bob])  ;; a missing email, not a user under 18
    (spouts/spill))     ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Bob", :age 40}]]
;;   ... INFO    :<-- legacy.signup/register-all
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

## In code written for bucket

Fall back to a second source and keep going:

```clojure
(def old-directory {"Bob" "bob@old.example.com"})

(defn email-from-directory [{:keys [name] :as user}]
  (if-let [email (old-directory name)]
    (-> (b/grab (assoc user :email email))                                       ;; a new bucket holding the user, with the email
        (log/info (str "found the email for " name " in the old directory")))    ;; with a log line
    (b/grab nil :errors [(str "no email for " name " in the old directory")])))  ;; a new failed bucket

(defn check-email-with-fallback [user]
  (b/recover (signup/check-email user)                   ;; check it the usual way
             (fn [_errors] (email-from-directory user))  ;; if that failed, look in the old directory
             :recover-if error/reported?))                     ;; but only when check-email reported the failure

(-> (b/grab bob)                        ;; a new bucket holding Bob
    (b/pass check-email-with-fallback)  ;; run check-email-with-fallback on the contents (no email, so the directory); pour its result and logs in
    (b/pass signup/create-account)      ;; run create-account on the contents; pour its result and logs in
    (spouts/spill))        ;; print the bucket; return its value
;; => {:name "Bob", :age 40, :email "bob@old.example.com", :active? true}
;; prints:
;;   ... INFO    :recovered from 1 error: ExceptionInfo: no email for Bob
;;   ... INFO    :found the email for Bob in the old directory
;;   ... INFO    :creating account for Bob
;;   === Bucket Value ===
;;   {:name "Bob", :age 40, :email "bob@old.example.com", :active? true}
```

`signup/check-email` reports a missing email as an error, so its entry's
`:kind` is `:reported` and the directory is tried. Had the check thrown
instead (a bug, a server down), the error would be `:thrown`, and
`:recover-if error/reported?` would leave it a failure instead of quietly
carrying on with an old address:

```clojure
(defn broken-check [_user]
  (throw (ex-info "mail server down" {})))

(-> (b/grab bob)                                          ;; a new bucket holding Bob
    (b/pass broken-check)                                 ;; the step throws: this bucket fails with a :thrown error
    (b/recover (fn [_errors] (email-from-directory bob))  ;; not a reported failure, so the handler isn't called
               :recover-if error/reported?)                     ;; the same bucket, still failed
    (spouts/spill))                          ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (thrown): ExceptionInfo: mail server down
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: mail server down
;;   ...
;;   === Bucket Value ===
;;   nil
```

## See also

[`fail`](fail.md) · [`failed?`](failed.md) · [index](README.md)
