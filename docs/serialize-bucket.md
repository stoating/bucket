# `serialize-bucket`

`serialize-bucket` turns a bucket into EDN or JSON text, to store it,
attach it to a ticket, or send it to another service.

## What this page calls

- `legacy/check-email`: existing code. It returns the user when they have
  an email.
- `wrap`: calls a legacy function and returns a bucket with the call traced
  in its logs (see [`wrap`](wrap.md)).
- `signup/check-email`, `signup/register`: steps written for bucket.
- `secret/mark`: marks a value as secret.
- `reserve/serialize-bucket`: the function this page is about.

## Signature and options

```clojure no-run
(reserve/serialize-bucket bucket & options)   ; => the serialized text
```

Options come after the bucket, in pairs:

| Option | Default | What it does |
|---|---|---|
| `:format` | `:edn` | `:edn` or `:json`. EDN keeps log times as epoch millis and exceptions as maps; JSON writes exceptions as their class name, message and stack trace text. |
| `:out` | `:both` | Where it goes: `:stdout`, `:file`, `:both` or `:none`. |
| `:dir` | `.` | The directory for the file. |
| `:name` | `bucket` | The base of the file name. |
| `:timestamp?` | `true` | Start the file name with a timestamp. |

## How `serialize-bucket` works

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
(legacy/check-email ann)
;; => {:name "Ann", :email "ann@example.com", :age 34}
```

## After: with `serialize-bucket`

```clojure
(-> (wrap legacy/check-email ann)             ;; call check-email: a new bucket with the result and trace
    (reserve/serialize-bucket :out :stdout))  ;; as EDN text, printed and returned
;; prints:
;;   {:id "...", :meta {}, :value {:name "Ann", :email "ann@example.com", :age 34}, :logs [{:depth 0, :time ..., :level :info, :value nil, :kind :enter, :fn "legacy.signup/check-email", :call {:event :enter, :fn "legacy.signup/check-email"}} {:depth 1, :time ..., :level :info, :value [{:name "Ann", :email "ann@example.com", :age 34}], :kind :args, :fn "legacy.signup/check-email"} {:depth 1, :time ..., :level :info, :value {:name "Ann", :email "ann@example.com", :age 34}, :kind :return, :fn "legacy.signup/check-email"} {:depth 0, :time ..., :level :info, :value nil, :kind :exit, :fn "legacy.signup/check-email", :call {:event :exit, :fn "legacy.signup/check-email"}}], :errors []}

(-> (wrap legacy/check-email ann)                           ;; the same bucket
    (reserve/serialize-bucket :format :json :out :stdout))  ;; as JSON text
;; prints:
;;   {"id":"...","meta":{},"value":{"name":"Ann","email":"ann@example.com","age":34},"logs":[{"depth":0,"time":...,"level":"info","value":null,"kind":"enter","fn":"legacy.signup/check-email","call":{"event":"enter","fn":"legacy.signup/check-email"}},{"depth":1,"time":...,"level":"info","value":[{"name":"Ann","email":"ann@example.com","age":34}],"kind":"args","fn":"legacy.signup/check-email"},{"depth":1,"time":...,"level":"info","value":{"name":"Ann","email":"ann@example.com","age":34},"kind":"return","fn":"legacy.signup/check-email"},{"depth":0,"time":...,"level":"info","value":null,"kind":"exit","fn":"legacy.signup/check-email","call":{"event":"exit","fn":"legacy.signup/check-email"}}],"errors":[]}
```

A failed bucket keeps its errors, and secrets never reach the text:

```clojure
(-> (signup/check-email bob)                  ;; a failed bucket
    (reserve/serialize-bucket :out :stdout))  ;; as EDN text, errors included
;; prints:
;;   {:id "...", :meta {}, :value nil, :logs [], :errors [{:kind :reported, :exception {:class "clojure.lang.ExceptionInfo", :message "no email for Bob", :data {:name "Bob"}, :stacktrace "clojure.lang.ExceptionInfo: no email for Bob\n{:name \"Bob\"}..."}, :message "no email for Bob"}]}

(-> (b/grab {:user "Ann" :card (secret/mark "4242 4242 4242 4242")})  ;; a bucket holding a secret
    (reserve/serialize-bucket :out :stdout))                          ;; as EDN text; the secret is redacted
;; prints:
;;   {:id "...", :meta {}, :value {:user "Ann", :card <redacted>}, :logs [], :errors []}
```

Written to a file:

```clojure
(-> (signup/register ann)                                                                 ;; a bucket: Ann, registered
    (reserve/serialize-bucket :out :file :dir "out/docs" :name "ann" :timestamp? false))  ;; as EDN text, to a file
;; prints:
;;   Bucket serialized to: out/docs/ann.edn
```

## See also

[`print`](print.md) · [`spill`](spill.md) · [`summarize`](summarize.md) ·
[index](README.md)
