(ns bucket.log.secret
  "Keeping secrets out of logs and printed output.

   Two ways to mark something secret:
   - mark a value: (mark \"hunter2\") returns a Secret that prints as
     <redacted> everywhere (pr, str, println, pprint, logs, spill,
     serialization). Use @s or (reveal s) to get the value back.
     `step` (and so `wrap`) passes marked arguments to the function still
     marked; with :unwrap-secrets? true it unwraps them first (see
     `reveal-all`) and hides the revealed values wherever they reappear
     during the call (see `*revealed*`).
   - flag a key: (flag-keys! :conn-str) redacts the value under that key, at
     any depth, wherever bucket logs or prints data (argument logs, spill,
     bucket/meta printing, serialization).

   What wrap and fill record in the logs is also stripped of what likely is
   a secret (see `redact-likely`): the values of keys named like :password or
   :api-key, and the passwords in URLs. A log entry never holds a secret, so
   nothing that prints it later can leak one.

   Reading on, top to bottom: each file is one level down.
   - bucket.log.secret.likely  what likely is a secret, and redacting it
   - bucket.log.secret.hide    hiding revealed strings, flagged keys and
                               marked values in text and data
   - bucket.log.secret.reveal  replacing marked values with what they hold
   - bucket.log.secret.marked  the Secret type"
  (:require [bucket.types :refer [Thunk]]
            [bucket.log.secret.hide :as hide]
            [bucket.log.secret.likely :as likely]
            [bucket.log.secret.marked :as marked]
            [bucket.log.secret.reveal :as reveal]
            [clojure.walk :as walk]))

(def redacted
  "Placeholder printed in place of a secret. A symbol, so it prints without
   quotes: {:db-url <redacted>}."
  marked/redacted)

(defn mark
  "Mark `value` as secret. The result prints as <redacted>; deref it (or call
   `reveal`) to get the value. Marking a Secret again returns it unchanged."
  {:malli/schema [:=> [:cat :any] :any]}
  [value]
  (when-not @marked/any-marked? (reset! marked/any-marked? true))
  (if (marked/secret? value) value (marked/->Secret value)))

(defn secret?
  "True when `x` was marked with `mark`."
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (marked/secret? x))

(defn reveal
  "The value inside a Secret; any other value is returned unchanged."
  {:malli/schema [:=> [:cat :any] :any]}
  [x]
  (if (secret? x) @x x))

(def ^:dynamic *revealed*
  "Strings revealed to the function being called (by `step`, and so `wrap`,
   unwrapping marked arguments). While bound, they are hidden from log
   entries, logged values and error entries created on this thread (and those
   that convey bindings, like future and pmap)."
  #{})

(defn reveal-all
  "Unwrap every marked value in `x` (at any depth of its maps, vectors, sets
   and lists; lazy sequences are left alone). Returns [revealed
   revealed-values], with x itself as `revealed` when nothing was marked."
  {:malli/schema [:=> [:cat :any] [:tuple :any [:vector :any]]]}
  [x]
  (if-not @marked/any-marked?
    [x []]
    (let [found (volatile! [])
          revealed (reveal/reveal-walk x found)]
      [revealed @found])))

(defn revealed-strings
  "The strings to hide for `values` that were revealed."
  {:malli/schema [:=> [:cat [:sequential :any]] [:set :string]]}
  [values]
  (->> values
       (mapcat reveal/strings-in)
       set))

(defn with-revealed
  "Call `thunk` (a function of no arguments) with the strings in `values`
   (revealed secrets) added to `*revealed*`, and return what it returns."
  {:malli/schema [:=> [:cat [:sequential :any] Thunk] :any]}
  [values thunk]
  (binding [*revealed* (into *revealed* (revealed-strings values))]
    (thunk)))

(def min-scrub-length
  "Revealed strings shorter than this are only hidden where they appear as a
   whole value, not inside other text (hiding every \"ab\" in every log line
   would garble the logs)."
  hide/min-scrub-length)

(defn scrub-with
  "Replace every occurrence of the `strings` (at least `min-scrub-length` long)
   in text `s` with <redacted>."
  {:malli/schema [:=> [:cat [:set :string] :any] :any]}
  [strings s]
  (hide/scrub-with strings s))

(defn scrub
  "`scrub-with` the strings currently in `*revealed*`."
  {:malli/schema [:=> [:cat :any] :any]}
  [s]
  (hide/scrub-with *revealed* s))

(defn scrub-value
  "A string value with the revealed strings hidden: the <redacted> placeholder
   when it is one of them, otherwise the text with them replaced."
  {:malli/schema [:function
                 [:=> [:cat :any] :any]
                 [:=> [:cat [:set :string] :any] :any]]}
  ([s] (hide/scrub-value *revealed* s))
  ([strings s] (hide/scrub-value strings s)))

(defn scrub-data
  "`data` with revealed strings hidden at any depth (see `scrub-value`)."
  {:malli/schema [:function
                 [:=> [:cat :any] :any]
                 [:=> [:cat [:set :string] :any] :any]]}
  ([data] (hide/scrub-data *revealed* data))
  ([strings data] (hide/scrub-data strings data)))

(def ^:dynamic *secret-keys*
  "Keys whose values are redacted wherever bucket logs or prints data, in
   addition to any :secret-keys passed to `bucket.wrap/wrap`. Set it once for
   an app with `flag-keys!`, or scope it with `binding`."
  #{})

(defn flag-keys!
  "Globally flag `ks` as secret: their values are redacted wherever bucket logs
   or prints data. Returns the full set of flagged keys."
  {:malli/schema [:=> [:cat [:* :any]] [:set :any]]}
  [& ks]
  (alter-var-root #'*secret-keys* into ks))

(defn unflag-keys!
  "Remove `ks` from the global set of flagged secret keys."
  {:malli/schema [:=> [:cat [:* :any]] [:set :any]]}
  [& ks]
  (alter-var-root #'*secret-keys* (fn [flagged] (apply disj flagged ks))))

(defn redact
  "Prepare `data` for logging or printing: replace marked Secrets with the
   <redacted> placeholder (so serializers that bypass print-method, like JSON,
   don't see the value either), redact flagged keys (the global
   `*secret-keys*` plus `extra-keys`), and what likely is a secret
   (`redact-likely`: the values of keys named like one, secrets in text).
   Key names stay: {:password <redacted>}."
  {:malli/schema [:function
                 [:=> [:cat :any] :any]
                 [:=> [:cat :any coll?] :any]]}
  ([data] (redact data #{}))
  ([data extra-keys]
   (let [revealed *revealed*]
     (->> (-> (walk/postwalk (partial hide/hide-secret revealed) data)
              (hide/redact-keys (into *secret-keys* extra-keys)))
          (walk/postwalk likely/hide-likely)))))

(defn likely-secret?
  "Does text likely hold a secret? :strict (default) also matches parts of
   words, erring towards hiding; :lenient only whole secret words. See
   bucket.log.secret.likely/likely-secret?."
  {:malli/schema [:function
                 [:=> [:cat :string] :boolean]
                 [:=> [:cat :string [:enum :strict :lenient]] :boolean]]}
  ([input] (likely/likely-secret? input))
  ([input strictness] (likely/likely-secret? input strictness)))

(defn hide-secret-text
  "Text `s` with what looks like a secret in it redacted: the passwords in
   URLs, values given to secret names (password=<redacted>) and HTTP
   credentials (Bearer <redacted>)."
  {:malli/schema [:=> [:cat :string] :string]}
  [s]
  (likely/hide-secret-text s))

(defn redact-checked
  "`data` as :check-secrets? keeps a message that isn't text: `redact`, then
   the value of each key or keyword argument naming a secret and each string
   that likely is one replaced by <redacted>, at `strictness` (:strict or
   :lenient, see bucket.log.secret.likely/hide-checked). Key names stay:
   {:password <redacted>}."
  {:malli/schema [:=> [:cat :any [:enum :strict :lenient]] :any]}
  [data strictness]
  (likely/hide-checked (redact data) strictness))

(defn redact-likely
  "`data` with what likely is a secret redacted, at any depth: the values of
   keys named like one (map keys and keyword arguments, see
   bucket.log.secret.likely/secret-name?) and secrets in text (see
   `hide-secret-text`). Lazy sequences are walked whole: give it data
   already cut down (bucket.log.limit/kept)."
  {:malli/schema [:=> [:cat :any] :any]}
  [data]
  (walk/postwalk likely/hide-likely data))
