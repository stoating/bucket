# `summarize`

`summarize` describes a bucket in a small map: its identity, how many logs
and errors it has, and what type of value it holds. Use it where the whole
bucket would be too much to print or send.

## What this page calls

- `legacy/register-all`: existing code. It registers every user and
  returns them, and throws at the first user without an email or under 18.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `b/gather-with`, `signup/register`: run a step over a batch, into one
  bucket (see [`gather-with`](gather-with.md)).
- `extra/summarize`: the function this page is about.

## Signature and options

```clojure no-run
(extra/summarize bucket)   ; => {:id :name :meta :value-type :log-count :error-count}
```

No options.

## How `summarize` works

It builds a map from the bucket:
- `:id`, `:meta`, and `:name` when the bucket has one;
- `:log-count` and `:error-count`;
- `:value-type`: `:nil`, `:string`, `:number`, `:boolean`, `:map`,
  `:vector`, `:seq`, `:set`, `:keyword`, `:symbol`, `:inst`, `:function`
  or `:unknown`. The value itself is left out.

## Before: the legacy code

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
```

## After: with `summarize`

```clojure
(-> (wrap legacy/register-all [ann dee])  ;; call register-all: a new bucket with the result and trace
    extra/summarize)                    ;; describe it in a small map
;; => {:id "...", :meta {}, :log-count 10, :error-count 0, :value-type :vector}

(-> (wrap legacy/register-all [ann bob])  ;; call register-all: a failed bucket with the trace
    extra/summarize)                    ;; describe it in a small map
;; => {:id "...", :meta {}, :log-count 6, :error-count 1, :value-type :nil}
```

The logs counted are the `-->`, `args:`, printed and `<--` lines of the
trace. A one-line status for a whole batch:

```clojure
(let [batch (b/gather-with signup/register [ann bob cy])          ;; one bucket for the batch
      {:keys [log-count error-count]} (extra/summarize batch)]  ;; its counts
  (str "nightly: " log-count " logs, " error-count " errors"))
;; => "nightly: 7 logs, 2 errors"
```

## See also

[`log-metrics`](log-metrics.md) · [`serialize-bucket`](serialize-bucket.md) ·
[index](README.md)
