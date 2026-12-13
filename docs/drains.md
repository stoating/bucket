# `drain-value`, `drain-errors`, `drain-logs`, `drain-meta`, `drain-id`, `drain-name`, `drain-timestamp`

The drains take one part out of a bucket, without printing anything. They
are how bucket code hands a plain value back to code that doesn't know
about buckets.

## What this page calls

- `legacy/order-total`: existing code. It returns the total of order
  lines and throws for a fruit it has no price for.
- `shop/checkout`: a step written for bucket that parses and prices a line.
- `b/gather-with`: runs a step over a batch, into one bucket (see
  [`gather-with`](gather-with.md)).
- the drains: the functions this page is about.
- `clojure.pprint/pprint`: prints a drained part in full.

## How the drains work

```clojure no-run
(spouts/drain-value bucket)      ; :value
(spouts/drain-errors bucket)     ; :errors, a vector of entry maps
(spouts/drain-logs bucket)       ; :logs, a vector of entry maps
(spouts/drain-meta bucket)       ; :meta
(spouts/drain-id bucket)         ; :id, a ULID string
(spouts/drain-name bucket)       ; :name, or nil
(spouts/drain-timestamp bucket)  ; creation time from the id, epoch millis
```

Each one reads a key of the bucket map; `drain-timestamp` decodes the time
stored in the id. They exist so that code says what it takes out of a
bucket, instead of reaching into the map.

Here is everything a bucket holds, part by part:

```clojure
(def priced (shop/checkout "pear:2"))  ;; a bucket: the pear line, priced

(spouts/drain-value priced)  ;; its value
;; => {:sku "pear", :qty 2, :total 1.5}

(clojure.pprint/pprint (spouts/drain-logs priced))  ;; its log entries
;; prints:
;;   [{:depth 0, :time ..., :level :info, :value "parsed pear:2"}
;;    {:depth 0,
;;     :time ...,
;;     :level :info,
;;     :value "priced 2 x pear"}]

(spouts/drain-errors (shop/checkout "kiwi:2"))  ;; the error entries of a failed bucket
;; => [{:kind :reported, :message "no price for kiwi"}]

(spouts/drain-meta priced)  ;; its meta
;; => {}

(spouts/drain-id priced)  ;; its id
;; => "..."

(spouts/drain-name (b/grab 1 :name "order-7"))  ;; the name of a named bucket
;; => "order-7"
```

The id is a 26-character [ULID](https://github.com/ulid/spec), different
every time, and `drain-timestamp` reads the creation time out of it.

A log entry holds the text (`:value`), its `:level`, its `:time` in epoch
milliseconds, and its `:depth`, the nesting level (printing indents each level by 4
spaces, or `:spacing`). An error entry holds a
`:message`, and an `:exception` or `:data` when there is one.

## Before: the legacy code

Legacy callers expect a number, or an exception:

```clojure
(legacy/order-total ["apple:4" "pear:2"])
;; => 3.5
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x pear

(legacy/order-total ["apple:4" "kiwi:2"])
;; throws: ExceptionInfo: no price for kiwi
;; prints:
;;   pricing 4 x apple
;;   pricing 2 x kiwi
```

## After: with the drains

New code computes the total with buckets and gives the legacy callers what
they expect: drain the value on success, turn the errors into an exception
on failure:

```clojure
(defn total-for-legacy-callers [lines]
  (let [priced (b/gather-with shop/checkout lines)                     ;; one bucket for the whole order
        messages (map :message (spouts/drain-errors priced))]          ;; the messages of its errors
    (if (b/failed? priced)                                             ;; any errors?
      (throw (ex-info (str "order failed: " (str/join ", " messages))  ;; yes: the exception legacy callers expect
                      {:errors (spouts/drain-errors priced)}))
      (reduce + (map :total (spouts/drain-value priced))))))           ;; no: the total, a plain number

(total-for-legacy-callers ["apple:4" "pear:2"])
;; => 3.5

(total-for-legacy-callers ["apple:4" "kiwi:2" "fig:1"])
;; throws: ExceptionInfo: order failed: no price for kiwi, no price for fig
```

Unlike the legacy code, the exception lists every problem, not just the
first.

## See also

[`spill`](spill.md) prints as it drains ·
[`collect-errors`](collect-errors.md) · [index](README.md)
