# Secrets

Passwords, tokens and connection strings must never reach a log, printed
output or a saved file. bucket hides them when a call is recorded, before
anything can print them: values you mark, values under keys you flag, and
anything that looks like a secret.

## What this page calls

- `secret/mark`: marks a value as secret.
- `secret/flag-keys!`, `secret/unflag-keys!`, `secret/*secret-keys*`: flag
  map keys whose values are secret.
- `wrap`: calls a function and returns a bucket with the call traced (see
  [`wrap`](wrap.md)).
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
`println` and `pprint`, in logs, in `spill` and in serialization. Deref a
marked value (or `secret/reveal` it) to use it.

`wrap` and `step` pass marked arguments on still marked, so nothing can
leak: a function written for bucket keeps them marked until it uses them,
and a plain function that needs the text gets the mark, which isn't the
text, so it fails rather than leak it:

```clojure
(defn check-password [user password]
  (= [user password] ["ann" "correct horse"]))

(-> (wrap check-password "ann" (secret/mark "correct horse"))  ;; check-password gets the mark, not the password
    (spouts/spill))                                           ;; print the bucket; return its value
;; => false
;; prints:
;;   ... INFO    :--> docs.page.secrets/check-password
;;   ... INFO    :    args: ["ann" <redacted>]
;;   ... INFO    :    returning: false
;;   ... INFO    :<-- docs.page.secrets/check-password
;;   === Bucket Value ===
;;   false
```

For a plain function that uses a secret, ask for it unwrapped with
`:unwrap-secrets? true`. Its text is hidden from everything recorded while
the function runs, but not from what the function returns, so use it for
functions that use the secret, not ones that keep it:

```clojure
(-> (wrap {:unwrap-secrets? true} check-password "ann" (secret/mark "correct horse"))  ;; check-password gets the real password
    (spouts/spill))                                                                 ;; print the bucket; return its value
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

When you know which map keys hold secrets, flag them: everywhere with
`secret/flag-keys!`, or for a scope by binding `secret/*secret-keys*`.
Their values are then always recorded as `<redacted>`, and the rest of the
map stays readable.

```clojure
(defn connect [config]
  (str "connected to " (:host config)))

(-> (binding [secret/*secret-keys* #{:conn-str}]                 ;; flag :conn-str while the call is recorded
      (wrap connect {:host "db.local" :conn-str "postgres://db"}))  ;; a new bucket
    (spouts/spill))                                   ;; print the bucket; return its value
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

## What looks secret

Unmarked and unflagged, some values still look secret, and are redacted
too, wherever bucket records, prints or writes them (recorded calls, every
part `spill` prints, logs included, `bucket/print`, `log/print` and
serialization): the values of keys named like a secret (`:password`,
`:token`, `:api-key`, `:secret`, `:authorization`, `:cookie`, ... in any
case or spelling, such as `:apiKey` or `"db_password"`), and in text, a
URL's password, `password=...` and the like, and `Bearer ...` credentials.
Key names stay readable (`{:password <redacted>}`), and so does the rest of
the text:

```clojure
(-> (wrap identity {:host "db.local" :api-key "k-123" :conn-str "postgres://u:pw@db"})  ;; a new bucket
    (spouts/spill :stdout [:logs :errors]))                                       ;; print the logs; return the value
;; => {:host "db.local", :api-key "k-123", :conn-str "postgres://u:pw@db"}
;; prints:
;;   ... INFO    :--> clojure.core/identity
;;   ... INFO    :    args: [{:host "db.local",
;;                            :api-key <redacted>,
;;                            :conn-str "postgres://u:<redacted>@db"}]
;;   ... INFO    :    returning: {:host "db.local",
;;                                :api-key <redacted>,
;;                                :conn-str "postgres://u:<redacted>@db"}
;;   ... INFO    :<-- clojure.core/identity
```

A name whose last word describes the secret rather than holding it
(`-source`, `-from`, `-count`, `-length`, `-type`, `-name`, `-path`,
`-file`, `-env`, `-url`, ...) stays readable: `:credential-source`,
`:token-count`. It's a heuristic, not a guarantee: mark values or flag keys
when you know what is secret.

## What is hidden, and the limits

Marked values are unwrapped at any depth of maps, vectors, sets and lists.
Lazy sequences are left alone. Every value `wrap` and `fill` record is a
copy taken when it is recorded, with its secrets already redacted, so no
log function or later printing can show them; the redaction comes after
the recording function (`:record-fn`), so a custom one can't skip it; a mutable value such as an
atom is recorded as it was then, `#atom {...}`. While the function runs, the revealed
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
- `fill` doesn't unwrap marked values: traced code receives the marked
  object itself. Leave the function that consumes the secret untraced,
  or flag its key.
- Flagged keys, and keys named like a secret, are redacted in recorded
  values, in every part `spill` and `bucket/print` print, and in
  serialization. The bucket's data keeps them as they are. Flagged keys
  match exactly, so `:conn-str` and `"conn-str"` are different keys. Output
  that a function prints itself is redacted only for marked values, not for
  flagged keys.

A function written to deref secrets itself needs nothing: `wrap`, `step`
and `bucketize` pass them marked by default. `secret/reveal` works on both
marked and plain values, so a function that uses it works either way.

## See also

[`wrap`](wrap.md) · [`bucketize`](bucketize.md) · [Logging](logging.md) ·
[`serialize-bucket`](serialize-bucket.md) · [index](README.md)
