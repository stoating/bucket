# `pour-in`

`pour-in` pours one bucket into another: the values combine, the logs and
errors of both are kept, and the bucket being filled keeps its identity.

## What this page calls

- `legacy/register-all`: existing code. It registers a batch of users and
  returns them in a vector, printing each account it creates, and throws at
  the first user without an email or under 18.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `spouts/pour-in`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value. Here it also prints the name, listed in `:stdout`.

## Signature and options

```clojure no-run
(spouts/pour-in to-bucket from-bucket & options)   ; => to-bucket, with from-bucket poured in
```

The result keeps `to-bucket`'s id and name. Options come after the
buckets, in pairs:

| Option | Default | What it does |
|---|---|---|
| `:type` | `:auto` | How the two values combine. `:auto` chooses by type: a function is applied to the to-value, maps merge, sequences concatenate, sets union, nil gives the other value, anything else `[from to]`. `:stir-in` is `(from-value to-value)`, `:gather` is `[from-value to-value]`, `:drop` keeps the to-value, and a function is called as `(f from-value to-value)`. |
| `:logs-fn` | `log/combine` | How the logs combine: a function called with from's log vector, then to's. `log/combine` keeps both, shared history once; `log/chronological` sorts them by `:time`. |
| `:errors-fn` | `concat` | How the errors combine: a function called with from's error vector, then to's (`concat`: both). |
| `:meta-fn` | `merge` | How the metas combine: a function called with from's meta, then to's (`merge`: to's keys win). |
| `:snapshot?` | `false` | `true` keeps to's meta, with from's added under `:previous-buckets` instead of combined. Can't be combined with `:meta-fn`. |
| `:name` | `to-bucket`'s | The name of the result. |

## How `pour-in` works

The first argument is the bucket being filled, so in a `->` chain the
threaded bucket is the one that continues: `(-> batch (spouts/pour-in late-signups))`.

1. **Identity**: the result keeps `to-bucket`'s id and name.
2. **Logs**: `from-bucket`'s first, then `to-bucket`'s. Entries poured in
   are tagged with the id of `from-bucket`.
3. **Errors**: both buckets' errors are kept.
4. **Meta**: merged, `to-bucket`'s keys winning.
5. **Value**: if either bucket failed, the values aren't combined and the
   value is `nil`. Otherwise `:type` says how they combine. `:auto`
   (default) picks by type: maps merge, sequences concatenate, sets
   union, a function is applied to the other value, `nil` gives the other
   value, anything else becomes `[from to]`. Or `:stir-in`, `:gather`,
   `:drop`, or a function `(fn [from to] ...)`.

`pour-in` is not a monad operation. [`gather`](gather.md) is the monadic
way to combine buckets; it makes a new one.

## Before: the legacy code

Combining two batches of legacy results is done by hand, and anything that
goes wrong in one call stops everything:

```clojure
(into (legacy/register-all [ann]) (legacy/register-all [dee]))
;; => [{:name "Ann", :email "ann@example.com", :age 34, :active? true}
;;     {:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
;;   email ok for Dee
;;   age ok for Dee
;;   creating account for Dee

(into (legacy/register-all [ann]) (legacy/register-all [bob]))
;; throws: ExceptionInfo: no email for Bob
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
```

## After: with `pour-in`

Wrap each call and pour the second batch into the first. Both values are
vectors, so the default `:type :auto` concatenates them, the poured-in
batch first, as its logs are:

```clojure
(-> (wrap legacy/register-all (b/grab [ann] :name "batch-1"))  ;; call register-all on a bucket named batch-1: batch-1 continues, with the result and trace
    (spouts/pour-in (wrap legacy/register-all [dee]))          ;; pour a second call's bucket into batch-1
    (spouts/spill :stdout [:name :logs :errors :value]))             ;; print batch-1, its name first; return its value
;; => [{:name "Dee", :email "dee@example.com", :age 52, :active? true}
;;     {:name "Ann", :email "ann@example.com", :age 34, :active? true}]
;; prints:
;;   === Bucket Name ===
;;   "batch-1"
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Dee", :email "dee@example.com", :age 52}]]
;;   ... INFO    :    email ok for Dee
;;   ... INFO    :    age ok for Dee
;;   ... INFO    :    creating account for Dee
;;   ... INFO    :    returning: [{:name "Dee", :email "dee@example.com", :age 52, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}]]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   === Bucket Value ===
;;   [{:name "Dee", :email "dee@example.com", :age 52, :active? true}
;;   {:name "Ann", :email "ann@example.com", :age 34, :active? true}]
```

The result is still `batch-1`, and the logs hold both calls: the batch that
was poured in, then batch-1's own. When one side fails:

```clojure
(-> (wrap legacy/register-all (b/grab [ann] :name "batch-2"))  ;; call register-all on a bucket named batch-2: batch-2 continues, with the result and trace
    (spouts/pour-in (wrap legacy/register-all [bob]))          ;; pour a second call's bucket, failed, into batch-2
    (spouts/spill :stdout [:name :logs :errors :value]))             ;; print batch-2, its name first; return its value
;; => nil
;; prints:
;;   === Bucket Name ===
;;   "batch-2"
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Bob", :age 40}]]
;;   ... INFO    :<-- legacy.signup/register-all
;;   ... INFO    :--> legacy.signup/register-all
;;   ... INFO    :    args: [[{:name "Ann", :email "ann@example.com", :age 34}]]
;;   ... INFO    :    email ok for Ann
;;   ... INFO    :    age ok for Ann
;;   ... INFO    :    creating account for Ann
;;   ... INFO    :    returning: [{:name "Ann", :email "ann@example.com", :age 34, :active? true}]
;;   ... INFO    :<-- legacy.signup/register-all
;;   error 1/1 (thrown): ExceptionInfo: no email for Bob
;;   from bucket: ...
;;   ex-data: {:name "Bob"}
;;   stacktrace:
;;   clojure.lang.ExceptionInfo: no email for Bob
;;   ...
;;   === Bucket Value ===
;;   nil
```

The error came from the poured-in bucket, so it says which bucket that
was.

## See also

[`gather`](gather.md) · [index](README.md)
