# `collect-errors`

`collect-errors` lists the errors of several buckets in one vector, each
tagged with the bucket it came from. The buckets themselves are left as
they are.

## What this page calls

- `legacy/order-total`: existing code. It returns the total of order
  lines and throws for a fruit it has no price for or a bad quantity.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `reserve/collect-errors`: the function this page is about.
- `error/handle`: prints error entries the way [`spill`](spill.md) does.
- `spouts/drain-id`: takes the id out of a bucket (see
  [`drain-*`](drains.md)).

## How `collect-errors` works

```clojure no-run
(reserve/collect-errors buckets)   ; => [{:message ... :bucket "<id>"} ...]
```

1. Take each bucket's `:errors`, in order.
2. Tag each entry with `:bucket`, the id of the bucket it came from
   (unless it already has one, from an earlier gather).
3. Return them all in one vector.

[`gather`](gather.md) collects the same errors, but also combines the
buckets into one failed bucket. `collect-errors` only reports.

## Before: the legacy code

Running orders one by one, the legacy way to collect failures is a `try`
around each call:

```clojure
(defn failures [orders]
  (into []
        (keep (fn [lines]
                (try
                  (legacy/order-total lines)
                  nil
                  (catch Exception e
                    {:order lines :message (ex-message e)}))))
        orders))

(failures [["apple:4"] ["kiwi:2"] ["pear:x"]])
;; => [{:order ["kiwi:2"], :message "no price for kiwi"} {:order ["pear:x"], :message "bad quantity in \"pear:x\""}]
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x kiwi
```

Each failure is a message, and the stack trace and data are gone.

## After: with `collect-errors`

Wrap each order, keep the buckets, and collect their errors. The `:bucket`
tag leads back to the order:

```clojure
(def orders [["apple:4"] ["kiwi:2"] ["pear:x"]])

(def results (map (fn [lines] (wrap legacy/order-total lines)) orders))  ;; one bucket per order

(-> (reserve/collect-errors results)  ;; every bucket's errors, each tagged with its bucket's id
    (error/handle :out :stdout))      ;; print them as spill would
;; prints:
;;   error 1/2 (thrown): ExceptionInfo: no price for kiwi
;;     from bucket: ...
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...
;;   error 2/2 (thrown): ExceptionInfo: bad quantity in "pear:x"
;;     from bucket: ...
;;     ex-data: {:line "pear:x"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: bad quantity in "pear:x"
;;   ...

(let [order-of (zipmap (map spouts/drain-id results) orders)]                       ;; bucket id -> the order it ran
  (mapv (fn [error] {:order (order-of (:bucket error)) :message (:message error)})  ;; the order an error came from
        (reserve/collect-errors results)))
;; => [{:order ["kiwi:2"], :message "no price for kiwi"} {:order ["pear:x"], :message "bad quantity in \"pear:x\""}]
```

Each error keeps its exception, data and stack trace, and each bucket its
trace of the call, for a closer look.

## See also

[`collect-logs`](collect-logs.md) · [`gather`](gather.md) ·
[`drain-errors`](drains.md) · [index](README.md)
