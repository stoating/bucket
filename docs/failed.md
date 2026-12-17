# `failed?`

`failed?` answers "did it work?" for a bucket: it is true when the bucket
has any errors, whatever its value.

## What this page calls

- `legacy/register-all`: existing code. It registers every user, printing
  each account it creates, and throws at the first user without an email
  or under 18.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `b/failed?`: the function this page is about.
- `spouts/drain-value`, `spouts/drain-errors`: take the value or the errors
  out of a bucket (see [`drain-*`](drains.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(b/failed? bucket)   ; => true when the bucket has errors
```

No options.

## How `failed?` works

It checks one thing: is the bucket's `:errors` vector non-empty? The value
plays no part. A failed bucket usually has the value `nil`, but a `nil`
value on its own is not a failure, and an error with no message still
counts.

## Before: the legacy code

Legacy code says "it didn't work" by throwing. To find out, the caller
needs a `try`, and the exception is all it gets:

```clojure
(defn respond [users]
  (try
    {:status 200 :body (legacy/register-all users)}
    (catch Exception e
      {:status 422 :body (ex-message e)})))

(respond [ann bob])
;; => {:status 422, :body "no email for Bob"}
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
```

The printed line went to the console, not into the response or any log.

## After: with `failed?`

Call the legacy code through `wrap`, then branch on `failed?`. Spill the
bucket so the whole story is kept:

```clojure
(defn respond-with-bucket [users]
  (let [bucket (wrap legacy/register-all users)]                       ;; call register-all: a new bucket with the result and trace
    (spouts/spill bucket :stdout [:logs :errors])                ;; print its logs and errors
    (if (b/failed? bucket)                                             ;; any errors?
      {:status 422 :body (map :message (spouts/drain-errors bucket))}  ;; yes: the error messages
      {:status 200 :body (spouts/drain-value bucket)})))               ;; no: the value

(respond-with-bucket [ann bob])
;; => {:status 422, :body ("no email for Bob")}
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;   {:name "Bob", :age 40}]]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :<-- legacy.signup/register-all
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;   ex-data: {:name "Bob"}
;;   stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...

(respond-with-bucket [ann dee])
;; => {:status 200, :body [{:name "Ann", :email "ann@example.com", :age 34, :active? true} {:name "Dee", :email "dee@example.com", :age 52, :active? true}]}
;; prints:
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}
;;                            {:name "Dee", :email "dee@example.com", :age 52}]]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    email ok for Dee
;;   ... INFO    :    age ok for Dee
;;   ... INFO    :    creating account for Dee
;;   ... INFO    :    returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;                                {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
```

## In code written for bucket

Split a batch into what worked and what didn't:

```clojure
(let [results (map signup/register [ann bob cy dee])  ;; one bucket per user
      worked (remove b/failed? results)               ;; the buckets that worked
      broken (filter b/failed? results)]              ;; and those that failed
  {:registered (->> worked
                    (map spouts/drain-value)          ;; their values: the users
                    (map :name))
   :errors (->> broken
                (mapcat spouts/drain-errors)          ;; all their error entries
                (map :message))})
;; => {:registered ("Ann" "Dee"), :errors ("no email for Bob" "Cy is under 18")}
```

## See also

[`bucket?`](is-bucket.md) · [`recover`](recover.md) ·
[`gather`](gather.md) combines a batch into one bucket · [index](README.md)
