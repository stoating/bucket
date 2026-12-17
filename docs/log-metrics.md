# `log-metrics`

`log-metrics` counts a bucket's log entries, per level, and measures the
time between the first and the last: a quick way to see how long a call
took and whether anything was skipped.

## What this page calls

- `legacy/register`: existing code. It checks a user and creates their
  account, printing what it does.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `signup/register`, `signup/greeting`: a step and a plain function
  written for bucket.
- `reserve/log-metrics`: the function this page is about.

## Signature and options

```clojure no-run
(reserve/log-metrics bucket)   ; => {:total-logs :log-levels :first-timestamp :last-timestamp :time-span}
```

No options.

## How `log-metrics` works

It reads the `:logs` vector and returns:
- `:total-logs`: the number of entries;
- `:log-levels`: how many of each level, like `{:info 5 :warning 1}`;
- `:first-timestamp`, `:last-timestamp`: the `:time` of the first and last
  entries, in epoch milliseconds;
- `:time-span`: the milliseconds between them (`nil` with fewer than two
  entries).

## Before: the legacy code

How long did this take? The legacy code doesn't say:

```clojure
(legacy/register ann)
;; => {:name "Ann", :email "ann@example.com", :age 34, :active? true}
;; prints:
;;   email ok for Ann
;;   age ok for Ann
;;   creating account for Ann
```

## After: with `log-metrics`

```clojure
(-> (wrap legacy/register ann)  ;; call register: a new bucket with the result and trace
    reserve/log-metrics)        ;; count and time its logs
;; => {:total-logs 7,
;;     :log-levels {:info 7},
;;     :first-timestamp ...,
;;     :last-timestamp ...,
;;     :time-span ...}
```

The seven entries are the trace of the call; the time span is how long it
ran. A skipped step shows up as a warning, which makes a quick alert for a
batch run:

```clojure
(-> (b/grab bob)                 ;; a new bucket holding Bob
    (b/pass signup/register)     ;; run register on the contents: it fails; its error and skips are poured in
    (b/stir-in signup/greeting)  ;; failed: skipped, with a warning
    reserve/log-metrics)         ;; count and time its logs
;; => {:total-logs 3,
;;     :log-levels {:warning 3},
;;     :first-timestamp ...,
;;     :last-timestamp ...,
;;     :time-span ...}
```

## See also

[`summarize`](summarize.md) · [`collect-logs`](collect-logs.md) ·
[index](README.md)
