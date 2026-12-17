# `collect-logs`

`collect-logs` lists the log entries of several buckets in one vector,
each tagged with the bucket it came from: one timeline for a batch.

## What this page calls

- `legacy/register`: existing code. It checks a user and creates their
  account, printing what it does.
- `signup/register`: the same, written for bucket.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `reserve/collect-logs`: the function this page is about.
- `log/print`: prints log entries the way [`spill`](spill.md) does.
- `log/filter`: keeps the log entries that match, here by level.

## Signature and options

```clojure no-run
(reserve/collect-logs buckets)   ; => [{:value ... :level ... :bucket "<id>"} ...]
```

No options. Entries come in bucket order, keep every key, and get a
`:bucket` key with the id of the bucket they came from, unless they
already have one.

## How `collect-logs` works

1. Take each bucket's `:logs`, in bucket order.
2. Tag each entry with `:bucket`, the id of the bucket it came from
   (unless it already has one).
3. Return them all in one vector. Entries keep every key (`:time`,
   `:level`, `:depth`, ...), so the result is a log vector like any
   other: print it, filter it, sort it by `:time`.

## Before: the legacy code

Two legacy calls print to the same console. Which line belongs to which
call?

```clojure
(do (legacy/register ann)
    (legacy/register dee))
;; => {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
;;   email ok for Dee
;;   age ok for Dee
;;   creating account for Dee
```

## After: with `collect-logs`

```clojure
(def runs (map (fn [user] (wrap legacy/register user)) [ann dee]))  ;; one bucket per call

(count (reserve/collect-logs runs))  ;; both buckets' logs, in one vector
;; => 14

(first (reserve/collect-logs runs))  ;; one entry, tagged with its bucket's id
;; => {:depth 0,
;;     :time ...,
;;     :level :info,
;;     :value nil,
;;     :kind :enter,
;;     :fn "legacy.signup/register",
;;     :call {:event :enter, :fn "legacy.signup/register"},
;;     :bucket "..."}
```

Each entry is the log entry of its bucket with `:bucket` added, the id it
came from. A traced call's entries are data (here, the `-->` of a call:
`:kind :enter` in `:fn`); printed, they make one readable timeline:

```clojure
(-> (reserve/collect-logs runs)  ;; both buckets' logs, in one vector
    (log/print :out :stdout))  ;; print them as spill would
;; prints:
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Ann", :email "ann@example.com", :age 34}]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    returning: {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;   ... INFO    :<-- legacy.signup/register
;;   ... INFO    :--> legacy.signup/register
;;   ... INFO    :    args: [{:name "Dee", :email "dee@example.com", :age 52}]
;;   ... INFO    :    email ok for Dee
;;   ... INFO    :    age ok for Dee
;;   ... INFO    :    creating account for Dee
;;   ... INFO    :    returning: {:name "Dee", :email "dee@example.com", :age 52, :active? true}
;;   ... INFO    :<-- legacy.signup/register
```

Pick out the warnings of a batch, with the bucket each came from:

```clojure
(def registrations (map signup/register [ann bob]))  ;; one bucket per user; Bob fails

(-> (reserve/collect-logs registrations)  ;; all their logs, in one vector
    (log/filter :level [:gte :warning]))  ;; keep warnings and worse
;; => [{:depth 0,
;;      :time ...,
;;      :level :warning,
;;      :value "skipped pass signup/check-age: the bucket has 1 error",
;;      :kind :skip,
;;      :fn "signup/check-age",
;;      :bucket "..."}
;;     {:depth 0,
;;      :time ...,
;;      :level :warning,
;;      :value "skipped pass signup/create-account: the bucket has 1 error",
;;      :kind :skip,
;;      :fn "signup/create-account",
;;      :bucket "..."}]
```

## See also

[`collect-errors`](collect-errors.md) · [`log-metrics`](log-metrics.md) ·
[`drain-logs`](drains.md) · [index](README.md)
