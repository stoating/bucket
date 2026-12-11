# `serialize-bucket`

`serialize-bucket` turns a bucket into EDN or JSON text, to store it,
attach it to a ticket, or send it to another service.

## What this page calls

- `legacy/parse-line`: existing code. It turns `"pear:2"` into
  `{:sku "pear" :qty 2}`.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `shop/checkout`: a step written for bucket.
- `secret/mark`: marks a value as secret.
- `reserve/serialize-bucket`: the function this page is about.

## How `serialize-bucket` works

```clojure no-run
(reserve/serialize-bucket bucket)
(reserve/serialize-bucket bucket :format :json :out :file :dir "..." :name "..." :timestamp? true)
```

1. **Make it text-safe**: errors become plain maps (an exception becomes
   its class, message, data and stack trace), and secrets are redacted.
2. **Write it** as EDN (`:format :edn`, the default: it reads back with
   `clojure.edn/read-string`) or JSON (`:format :json`).
3. **Output it** per `:out`: `:both` (default), `:stdout`, `:file` or
   `:none`. The file is `bucket.edn` or `bucket.json` in the current
   directory unless `:dir` and `:name` say otherwise.
4. **Return the text.**

## Before: the legacy code

```clojure
(legacy/parse-line "pear:2")
;; => {:sku "pear", :qty 2}
```

## After: with `serialize-bucket`

```clojure
(-> (wrap legacy/parse-line "pear:2")         ;; call parse-line: a new bucket with the result and trace
    (reserve/serialize-bucket :out :stdout))  ;; as EDN text, printed and returned
;; prints:
;;   {:id "...", :meta {}, :value {:sku "pear", :qty 2}, :logs [{:indent 0, :time ..., :level :info, :value "--> legacy.shop/parse-line", :indent-next 4, :call {:event :enter, :fn "legacy.shop/parse-line"}} {:indent 4, :time ..., :level :info, :value "args: [\"pear:2\"]", :indent-next 4} {:indent 4, :time ..., :level :info, :value "returning: {:sku \"pear\", :qty 2}", :indent-next 4} {:indent 0, :time ..., :level :info, :value "<-- legacy.shop/parse-line", :indent-next 0, :call {:event :exit, :fn "legacy.shop/parse-line"}}], :errors []}

(-> (wrap legacy/parse-line "pear:2")                       ;; the same bucket
    (reserve/serialize-bucket :format :json :out :stdout))  ;; as JSON text
;; prints:
;;   {"id":"...","meta":{},"value":{"sku":"pear","qty":2},"logs":[{"indent":0,"time":...,"level":"info","value":"--> legacy.shop/parse-line","indent-next":4,"call":{"event":"enter","fn":"legacy.shop/parse-line"}},{"indent":4,"time":...,"level":"info","value":"args: [\"pear:2\"]","indent-next":4},{"indent":4,"time":...,"level":"info","value":"returning: {:sku \"pear\", :qty 2}","indent-next":4},{"indent":0,"time":...,"level":"info","value":"<-- legacy.shop/parse-line","indent-next":0,"call":{"event":"exit","fn":"legacy.shop/parse-line"}}],"errors":[]}
```

A failed bucket keeps its errors, and secrets never reach the text:

```clojure
(-> (shop/checkout "kiwi:2")                  ;; a failed bucket
    (reserve/serialize-bucket :out :stdout))  ;; as EDN text, errors included
;; prints:
;;   {:id "...", :meta {}, :value nil, :logs [{:indent 0, :time ..., :level :info, :value "parsed kiwi:2"}], :errors [{:message "no price for kiwi"}]}

(-> (b/grab {:user "ann" :card (secret/mark "4242 4242 4242 4242")})  ;; a bucket holding a secret
    (reserve/serialize-bucket :out :stdout))                          ;; as EDN text; the secret is redacted
;; prints:
;;   {:id "...", :meta {}, :value {:user "ann", :card <redacted>}, :logs [], :errors []}
```

Written to a file:

```clojure
(-> (shop/checkout "pear:2")                                                               ;; a bucket: the pear line, priced
    (reserve/serialize-bucket :out :file :dir "out/docs" :name "pear" :timestamp? false))  ;; as EDN text, to a file
;; prints:
;;   Bucket serialized to: out/docs/pear.edn
```

## See also

[`print`](print.md) · [`spill`](spill.md) · [`summarize`](summarize.md) ·
[index](README.md)
