# `grab`

`grab` puts a value in a fresh bucket. It is how every bucket starts, and
how a step returns its result.

## What this page calls

- `legacy/parse-line`: existing code. It turns `"apple:4"` into
  `{:sku "apple" :qty 4}` and throws on a bad quantity.
- `b/grab`: the function this page is about.
- `log/info`: adds an `:info` line to a bucket's logs.
- `b/print`: prints the whole bucket, every key (see [`print`](print.md)).
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `grab` works

```clojure no-run
(b/grab)                    ; an empty bucket, value nil
(b/grab value)
(b/grab value :logs [...] :errors [...] :meta {...} :name "...")
```

`grab` builds a plain map:

1. a fresh `:id`, a [ULID](https://github.com/ulid/spec): unique, and
   sortable by creation time;
2. the `:value` you gave (the first argument is always the value, so
   `(b/grab :meta)` holds the keyword `:meta`);
3. `:logs` and `:errors`, empty unless given. An error may be a string, an
   exception or a map; each becomes an entry like `{:message "..."}`. Any
   error at all marks the bucket failed;
4. `:meta`, a map for your own data (default `{}`), and `:name` only when
   you give one.

`grab` runs no code of yours, so it catches nothing. Options are checked
right away: a misspelled one throws, with a suggestion.

## The monad underneath

`grab` is the monad operation **pure** (also called return): put a plain
value in the monad, with nothing else. The generic version is `monad/pure`
on the bare Bucket instance:

```clojure
(-> (monad/pure bucket-monad/instance {:sku "apple" :qty 4})  ;; pure: a new bucket holding the map
    (b/print :out :stdout))                                   ;; print every key of the bucket
;; prints:
;;   === Bucket ===
;;   {:id "...",
;;    :meta {},
;;    :value {:sku "apple", :qty 4},
;;    :logs [],
;;    :errors []}

(-> (b/grab {:sku "apple" :qty 4})  ;; grab: a new bucket holding the map
    (b/print :out :stdout))         ;; print every key of the bucket
;; prints:
;;   === Bucket ===
;;   {:id "...",
;;    :meta {},
;;    :value {:sku "apple", :qty 4},
;;    :logs [],
;;    :errors []}
```

The two make the same bucket. Bucket ideas that are not part of pure:
- **Options.** `grab` can start a bucket with logs, errors, meta and a
  name. Pure only ever takes the value.
- **An id.** Every bucket gets a fresh one, so two `grab`s of the same
  value are not `=`. The monad laws hold for buckets compared without
  their `:id`.

## Before: the legacy code

```clojure
(legacy/parse-line "apple:4")
;; => {:sku "apple", :qty 4}
```

The result is just a map. Nothing records where it came from or what
happened while it was made.

## After: with `grab`

Grab the result at the point where new code starts using it, and give it a
name and some meta to travel with it:

```clojure
(-> (legacy/parse-line "apple:4")                    ;; the legacy result, a plain map
    (b/grab :name "line-1" :meta {:source :legacy})  ;; a new bucket holding it, with a name and meta
    (b/print :out :stdout))                          ;; print every key of the bucket
;; prints:
;;   === Bucket ===
;;   {:id "...",
;;    :meta {:source :legacy},
;;    :value {:sku "apple", :qty 4},
;;    :logs [],
;;    :errors [],
;;    :name "line-1"}
```

`grab` doesn't protect the call inside it: the legacy function runs before
`grab` does, so its exception escapes:

```clojure
(b/grab (legacy/parse-line "apple:four"))  ;; parse-line throws before grab is called
;; throws: ExceptionInfo: bad quantity in "apple:four"
```

To turn a throw into an error, call the legacy function through
[`wrap`](wrap.md), [`bucketize`](bucketize.md) or [`fill`](fill.md).

## In code written for bucket

A step returns its result with `grab`: the value with a log line when it
worked, `nil` with an error when it didn't. This is how `shop/price` is
written:

```clojure
(defn reserve-stock [{:keys [sku qty] :as item}]
  (if (<= qty 10)
    (-> (b/grab (assoc item :reserved true))                   ;; worked: a new bucket holding the item
        (log/info (str "reserved " qty " x " sku)))            ;; with a log line saying what was done
    (b/grab nil :errors [(str "only 10 " sku " in stock")])))  ;; didn't: a new failed bucket, value nil

(-> (reserve-stock {:sku "apple" :qty 4})  ;; the step's bucket
    (spouts/spill :out :stdout))           ;; print the bucket; return its value
;; => {:sku "apple", :qty 4, :reserved true}
;; prints:
;;   ... INFO    :reserved 4 x apple
;;   === Bucket Value ===
;;   {:sku "apple", :qty 4, :reserved true}

(-> (reserve-stock {:sku "apple" :qty 40})  ;; the step's bucket, failed
    (spouts/spill :out :stdout))            ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1 (reported): only 10 apple in stock
;;   === Bucket Value ===
;;   nil
```

## See also

[`fail`](fail.md) adds errors to a bucket you already have ·
[`pass`](pass.md) runs the next step · [index](README.md)
