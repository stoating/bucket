# `pour-in`

`pour-in` pours one bucket into another: the values combine, the logs and
errors of both are kept, and the bucket being filled keeps its identity.

## What this page calls

- `legacy/parse-line` and `legacy/unit-price`: existing code. One parses
  `"pear:2"` into `{:sku "pear" :qty 2}`, the other looks up the price of
  one fruit. Both throw on bad input.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `spouts/pour-in`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value. Here it also prints the name, with `:name-out`.

## How `pour-in` works

```clojure no-run
(spouts/pour-in to-bucket from-bucket)
(spouts/pour-in to-bucket from-bucket :type :auto :logs :concat :errors :collect :meta :merge :name "...")
```

The first argument is the bucket being filled, so in a `->` chain the
threaded bucket is the one that continues: `(-> order (spouts/pour-in shipping))`.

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

Combining two legacy results is done by hand, and anything that goes
wrong in one call stops everything:

```clojure
(assoc (legacy/parse-line "pear:2") :unit (legacy/unit-price "pear"))
;; => {:sku "pear", :qty 2, :unit 0.75}

(assoc (legacy/parse-line "kiwi:2") :unit (legacy/unit-price "kiwi"))
;; throws: ExceptionInfo: no price for kiwi
```

## After: with `pour-in`

Wrap each call and pour the price into the parsed line. The `:type`
function says where the price goes:

```clojure
(defn add-unit-price [unit item]
  (assoc item :unit unit))

(-> (wrap legacy/parse-line (b/grab "pear:2" :name "line-1"))              ;; call parse-line on a bucket named line-1: line-1 continues, with the result and trace
    (spouts/pour-in (wrap legacy/unit-price "pear") :type add-unit-price)  ;; pour a second call's bucket into line-1
    (spouts/spill :out :stdout :name-out :stdout))                         ;; print line-1, its name first; return its value
;; => {:sku "pear", :qty 2, :unit 0.75}
;; prints:
;;   === Bucket Name ===
;;   "line-1"
;;   ... INFO    :--> legacy.shop/unit-price
;;   ... INFO    :    args: ["pear"]
;;   ... INFO    :    returning: 0.75
;;   ... INFO    :<-- legacy.shop/unit-price
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["pear:2"]
;;   ... INFO    :    returning: {:sku "pear", :qty 2}
;;   ... INFO    :<-- legacy.shop/parse-line
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2, :unit 0.75}
```

The result is still `line-1`, and the logs hold both calls: the price
lookup that was poured in, then the parsing. When one side fails:

```clojure
(-> (wrap legacy/parse-line (b/grab "kiwi:2" :name "line-2"))              ;; call parse-line on a bucket named line-2: line-2 continues, with the result and trace
    (spouts/pour-in (wrap legacy/unit-price "kiwi") :type add-unit-price)  ;; pour a second call's bucket into line-2
    (spouts/spill :out :stdout :name-out :stdout))                         ;; print line-2, its name first; return its value
;; => nil
;; prints:
;;   === Bucket Name ===
;;   "line-2"
;;   ... INFO    :--> legacy.shop/unit-price
;;   ... INFO    :    args: ["kiwi"]
;;   ... INFO    :<-- legacy.shop/unit-price
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["kiwi:2"]
;;   ... INFO    :    returning: {:sku "kiwi", :qty 2}
;;   ... INFO    :<-- legacy.shop/parse-line
;;   error 1/1 (thrown): ExceptionInfo: no price for kiwi
;;     from bucket: ...
;;     ex-data: {:sku "kiwi"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: no price for kiwi
;;   ...
;;   === Bucket Value ===
;;   nil
```

The error came from the poured-in bucket, so it says which bucket that
was.

## See also

[`gather`](gather.md) · [index](README.md)
