# Secrets

Passwords, tokens and connection strings must never reach a log, printed
output or a saved file. bucket hides them in two ways: mark the value, or
flag the key it sits under.

## What this page calls

- `secret/mark`: marks a value as secret.
- `secret/flag-keys!`, `secret/unflag-keys!`, `secret/*secret-keys*`: flag
  map keys whose values are secret.
- `wrap`: calls a function and returns a bucket with the call traced (see
  [`wrap`](wrap.md)); `:secret-keys` flags keys for one call.
- `spouts/spill`: prints a bucket's logs, errors and value, then returns
  the value.

## Signature and options

```clojure no-run
(secret/mark value)            ; => value, marked: prints as <redacted>; deref it to get the value
(secret/flag-keys! & ks)       ; flag keys everywhere; => every flagged key
(secret/unflag-keys! & ks)     ; remove flags
(binding [secret/*secret-keys* #{...}] ...)   ; flag keys for a scope
```

No options.

## Marking a value

A marked value prints as `<redacted>` everywhere: with `pr`, `str`,
`println` and `pprint`, in logs, in `spill` and in serialization. `wrap`
and `bucketize` unwrap marked arguments, so ordinary functions get the real
value. Deref a marked value (or `secret/reveal` it) to use it yourself.

```clojure
(defn check-password [user password]
  (= [user password] ["ann" "correct horse"]))

(-> (wrap check-password "ann" (secret/mark "correct horse"))  ;; call check-password with the real password: a new bucket
    (spouts/spill :out :stdout))                               ;; print the bucket; return its value
;; => true
;; prints:
;;   ... INFO    :--> docs.page.secrets/check-password
;;   ... INFO    :    args: ["ann" <redacted>]
;;   ... INFO    :    returning: true
;;   ... INFO    :<-- docs.page.secrets/check-password
;;   === Bucket Value ===
;;   true
```

## Flagging keys

When you know which map keys hold secrets, flag them: per call with
`:secret-keys`, everywhere with `secret/flag-keys!`, or for a scope by
binding `secret/*secret-keys*`. Their values are then always logged as
`<redacted>`, and the rest of the map stays readable.

```clojure
(defn connect [config]
  (str "connected to " (:host config)))

(-> (wrap {:secret-keys #{:conn-str}} connect {:host "db.local" :conn-str "postgres://u:pw@db"})  ;; flag :conn-str for this call: a new bucket
    (spouts/spill :out :stdout))                                                                  ;; print the bucket; return its value
;; => "connected to db.local"
;; prints:
;;   ... INFO    :--> docs.page.secrets/connect
;;   ... INFO    :    args: [{:host "db.local", :conn-str <redacted>}]
;;   ... INFO    :    returning: "connected to db.local"
;;   ... INFO    :<-- docs.page.secrets/connect
;;   === Bucket Value ===
;;   "connected to db.local"
```

```clojure no-run
(secret/flag-keys! :conn-str :db/password)            ; everywhere
(binding [secret/*secret-keys* #{:conn-str}] ...)     ; for a scope
(secret/unflag-keys! :db/password)                    ; remove a flag
```

## What is hidden, and the limits

Marked values are unwrapped at any depth of maps, vectors, sets and lists.
Lazy sequences are left alone. While the function runs, the revealed
strings are hidden from everything bucket records: printed output, `args:`
lines of nested wrapped calls, the `returning:` line, and error messages,
`ex-data` and stack traces, including when the bucket is printed or
serialized later.

The limits:

- The bucket's `:value` is the function's result as it is. If the function
  returns the secret, `:value` holds the plain string. Mark it again if you
  need to.
- Strings shorter than 4 characters are hidden only where they appear as a
  whole value, not inside other text, which would garble the logs.
- `fill` doesn't unwrap marked values: funneled code receives the marked
  object itself. Keep the function that consumes the secret out of the
  funnels, or flag its key.
- Flagged keys are redacted in argument logs, in `spill`'s bucket and meta
  output, and in serialization, even with `:check-secrets? false`. Keys
  match exactly, so `:conn-str` and `"conn-str"` are different keys. Output
  that a function prints itself is redacted only for marked values, not for
  flagged keys.

For a function written to deref secrets itself, pass `{:unmark-args :never}`
to `wrap` (`:unmark-args :never` for `bucketize`). `secret/reveal` works on
both marked and plain values, so a function that uses it works either way.

## See also

[`wrap`](wrap.md) · [`bucketize`](bucketize.md) · [Logging](logging.md) ·
[`serialize-bucket`](serialize-bucket.md) · [index](README.md)
