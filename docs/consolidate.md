# `consolidate`

`consolidate` flattens a bucket whose value is another bucket into one
bucket.

## What this page calls

- `legacy/parse-line`: existing code. It turns `"pear:2"` into
  `{:sku "pear" :qty 2}` and throws on a bad quantity.
- `wrap`: turns a legacy function into one that returns a bucket (see
  [`wrap`](wrap.md)).
- `b/grab`, `b/stir-in`: put a value in a bucket, apply a function to it
  (see [`grab`](grab.md), [`stir-in`](stir-in.md)).
- `b/consolidate`: the function this page is about.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## How `consolidate` works

```clojure no-run
(b/consolidate bucket)
(b/consolidate bucket :meta :merge)
```

1. **Did the outer bucket fail?** Then it is returned as it is.
2. **Is the value a bucket?** If not, the result fails with an error
   saying so. Nothing is thrown.
3. **Take the inside out**: the inner bucket's value and errors become the
   outer bucket's, the inner logs are added after the outer ones, and the
   two metas merge (`:meta` chooses how). The outer bucket's id and name
   are kept.

## The monad underneath

`consolidate` is the monad operation **join**. In
[src/monad.clj](../src/monad.clj) it is bind with `identity` as the step:
`(bind m mmv identity)`. The generic version is `monad/join`:

```clojure
(let [nested (b/grab (b/grab "pear"))]           ;; a bucket whose value is a bucket holding "pear"
  (-> (monad/join bucket-monad/instance nested)  ;; join: the inner bucket's value, in the outer bucket
      (spouts/spill :out :stdout)))              ;; print the bucket; return its value
;; => "pear"
;; prints:
;;   === Bucket Value ===
;;   "pear"

(-> (b/grab (b/grab "pear"))      ;; a bucket whose value is a bucket holding "pear"
    (b/consolidate)               ;; pour the inner bucket into this one
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => "pear"
;; prints:
;;   === Bucket Value ===
;;   "pear"
```

The same on a bucket of a bucket. On a value that isn't a bucket:

```clojure
(let [flat (b/grab "pear")]                    ;; a bucket holding a string, not a bucket
  (-> (monad/join bucket-monad/instance flat)  ;; join: fails
      (spouts/spill :out :stdout)))            ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1: bind: the step must return a bucket (use grab), but it returned java.lang.String
;;   === Bucket Value ===
;;   nil

(-> (b/grab "pear")               ;; a bucket holding a string, not a bucket
    (b/consolidate)               ;; fails, saying why
    (spouts/spill :out :stdout))  ;; print the bucket; return its value
;; => nil
;; prints:
;;   error 1/1: consolidate: the value must be a bucket, but it is java.lang.String
;;   === Bucket Value ===
;;   nil
```

Bucket ideas that are not part of join:
- **The error says what went wrong in your terms.** The generic join only
  knows it called a step (`identity`) that didn't return a bucket; the
  bucket version names `consolidate` and what the value was.
- **`:meta`** chooses how the outer and inner meta combine.

## Before: the legacy code

```clojure
(legacy/parse-line "pear:2")
;; => {:sku "pear", :qty 2}
```

## After: with `consolidate`

A bucket in a bucket usually happens by accident: a function that returns
a bucket is applied with [`stir-in`](stir-in.md), which puts whatever the
function returns in as the value:

```clojure
(-> (b/grab "pear:2")                     ;; a new bucket holding "pear:2"
    (b/stir-in (wrap legacy/parse-line))  ;; run the wrapped parse-line on the contents; put its whole bucket back in as the value
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; prints:
;;   === Bucket Value ===
;;   {:id "...",
;;    :meta {},
;;    :value {:sku "pear", :qty 2},
;;    :logs
;;    [{:indent 0,
;;      :time ...,
;;      :level :info,
;;      :value "--> legacy.shop/parse-line",
;;      :indent-next 4,
;;      :call {:event :enter, :fn "legacy.shop/parse-line"}}
;;     {:indent 4,
;;      :time ...,
;;      :level :info,
;;      :value "args: [\"pear:2\"]",
;;      :indent-next 4}
;;     {:indent 4,
;;      :time ...,
;;      :level :info,
;;      :value "returning: {:sku \"pear\", :qty 2}",
;;      :indent-next 4}
;;     {:indent 0,
;;      :time ...,
;;      :level :info,
;;      :value "<-- legacy.shop/parse-line",
;;      :indent-next 0,
;;      :call {:event :exit, :fn "legacy.shop/parse-line"}}],
;;    :errors []}
```

The outer bucket has no logs, and its value is the whole wrapped call,
logs and all. `consolidate` brings the inner bucket's logs and value up
into the outer bucket:

```clojure
(-> (b/grab "pear:2")                     ;; a new bucket holding "pear:2"
    (b/stir-in (wrap legacy/parse-line))  ;; run the wrapped parse-line on the contents; put its whole bucket back in as the value
    b/consolidate                         ;; pour the inner bucket (value and logs) into this one
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; => {:sku "pear", :qty 2}
;; prints:
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["pear:2"]
;;   ... INFO    :    returning: {:sku "pear", :qty 2}
;;   ... INFO    :<-- legacy.shop/parse-line
;;   === Bucket Value ===
;;   {:sku "pear", :qty 2}
```

[`pass`](pass.md) does both in one go: it is `stir-in` followed by
`consolidate`. A failure inside comes up the same way:

```clojure
(-> (b/grab "pear:two")                   ;; a new bucket holding "pear:two"
    (b/stir-in (wrap legacy/parse-line))  ;; run the wrapped parse-line on the contents; put its whole bucket back in as the value
    b/consolidate                         ;; pour the inner bucket (error and logs) into this one
    (spouts/spill :out :stdout))          ;; print the bucket; return its value
;; => nil
;; prints:
;;   ... INFO    :--> legacy.shop/parse-line
;;   ... INFO    :    args: ["pear:two"]
;;   ... INFO    :<-- legacy.shop/parse-line
;;   error 1/1: ExceptionInfo: bad quantity in "pear:two"
;;     ex-data: {:line "pear:two"}
;;     stacktrace:
;;   clojure.lang.ExceptionInfo: bad quantity in "pear:two"
;;   ...
;;   === Bucket Value ===
;;   nil
```

## See also

[`pass`](pass.md) · [`stir-in`](stir-in.md) · [index](README.md)
