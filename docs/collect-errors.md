# `collect-errors`

`collect-errors` lists the errors of several buckets in one vector, each
tagged with the bucket it came from. The buckets themselves are left as
they are.

## What this page calls

- `legacy/register`: existing code. It checks a user and creates their
  account, and throws when the user has no email or is under 18.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `reserve/collect-errors`: the function this page is about.
- `error/handle`: prints error entries the way [`spill`](spill.md) does.
- `spouts/drain-id`: takes the id out of a bucket (see
  [`drain-*`](drains.md)).

## Signature and options

```clojure no-run
(reserve/collect-errors buckets)   ; => [{:message ... :bucket "<id>"} ...]
```

No options. Each entry gets a `:bucket` key with the id of the bucket it
came from, unless it already has one.

## How `collect-errors` works

1. Take each bucket's `:errors`, in order.
2. Tag each entry with `:bucket`, the id of the bucket it came from
   (unless it already has one, from an earlier gather).
3. Return them all in one vector.

[`gather`](gather.md) collects the same errors, but also combines the
buckets into one failed bucket. `collect-errors` only reports.

## Before: the legacy code

Registering users one by one, the legacy way to collect failures is a
`try` around each call:

```clojure
(defn failures [users]
  (into []
        (keep (fn [user]
                (try
                  (legacy/register user)
                  nil
                  (catch Exception e
                    {:user (:name user) :message (ex-message e)}))))
        users))

(failures [ann bob cy])
;; => [{:user "Bob", :message "no email for Bob"}
;;     {:user "Cy", :message "Cy is under 18"}]
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
;;   email ok for Cy
```

Each failure is a message, and the stack trace and data are gone.

## After: with `collect-errors`

Wrap each call, keep the buckets, and collect their errors. The `:bucket`
tag leads back to the user:

```clojure
(def users [ann bob cy])

(def results (map (fn [user] (wrap legacy/register user)) users))  ;; one bucket per user

(-> (reserve/collect-errors results)  ;; every bucket's errors, each tagged with its bucket's id
    (error/handle :out :stdout))  ;; print them as spill would
;; prints:
;;   error 1/2 (thrown): ExceptionInfo: no email for Bob
;;     from bucket: ...
;;     ex-data: {:name "Bob"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   error 2/2 (thrown): ExceptionInfo: Cy is under 18
;;     from bucket: ...
;;     ex-data: {:name "Cy", :age 15}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: Cy is under 18
;;   ...

(let [user-of (zipmap (map spouts/drain-id results) users)]  ;; bucket id -> the user it registered
  (mapv (fn [error]
          {:user (:name (user-of (:bucket error)))             ;; the user the error came from
           :message (:message error)})                         ;; and what went wrong
        (reserve/collect-errors results)))
;; => [{:user "Bob", :message "no email for Bob"}
;;     {:user "Cy", :message "Cy is under 18"}]
```

Each error keeps its exception, data and stack trace, and each bucket its
trace of the call, for a closer look.

## See also

[`collect-logs`](collect-logs.md) · [`gather`](gather.md) ·
[`drain-errors`](drains.md) · [index](README.md)
