(ns bucket.log.secret
  "Keeping secrets out of logs and printed output.

   Two ways to mark something secret:
   - mark a value: (mark \"hunter2\") returns a Secret that prints as
     <redacted> everywhere (pr, str, println, pprint, logs, spill,
     serialization). Use @s or (reveal s) to get the value back.
     `wrap` and `bucketize` unwrap marked arguments before calling the
     function (see `reveal-all`), and hide the revealed values wherever they
     reappear during the call (see `*revealed*`).
   - flag a key: (flag-keys! :conn-str) redacts the value under that key, at
     any depth, wherever bucket logs or prints data (argument logs, spill,
     bucket/meta printing, serialization). `wrap` also takes :secret-keys."
  (:require [clojure.pprint :as pp]
            [clojure.string :as str]
            [clojure.walk :as walk]))

(def redacted
  "Placeholder printed in place of a secret. A symbol, so it prints without
   quotes: {:db-url <redacted>}."
  '<redacted>)

(deftype Secret [value]
  clojure.lang.IDeref
  (deref [_] value)
  Object
  (toString [_] (str redacted))
  (equals [_ other] (and (instance? Secret other) (= value (.-value ^Secret other))))
  (hashCode [_] (hash value)))

(defmethod print-method Secret [_ ^java.io.Writer w]
  (.write w (str redacted)))

(defmethod print-dup Secret [_ ^java.io.Writer w]
  (.write w (str redacted)))

;; pprint dispatches IDeref values to a printer that shows their contents
(defmethod pp/simple-dispatch Secret [_]
  (pr redacted))

(defmethod pp/code-dispatch Secret [_]
  (pr redacted))

(defonce ^:private any-marked?
  ;; set once the first secret is marked, so code that never marks anything
  ;; doesn't pay for looking for secrets in arguments
  (atom false))

(defn mark
  "Mark `value` as secret. The result prints as <redacted>; deref it (or call
   `reveal`) to get the value. Marking a Secret again returns it unchanged."
  [value]
  (when-not @any-marked? (reset! any-marked? true))
  (if (instance? Secret value) value (->Secret value)))

(defn secret?
  "True when `x` was marked with `mark`."
  [x]
  (instance? Secret x))

(defn reveal
  "The value inside a Secret; any other value is returned unchanged."
  [x]
  (if (secret? x) @x x))

(def min-scrub-length
  "Revealed strings shorter than this are only hidden where they appear as a
   whole value, not inside other text (hiding every \"ab\" in every log line
   would garble the logs)."
  4)

(def ^:dynamic *revealed*
  "Strings revealed to the function being called (by `wrap` or `bucketize`
   unwrapping marked arguments). While bound, they are hidden from log
   entries, logged values and error entries created on this thread (and those
   that convey bindings, like future and pmap)."
  #{})

(defn- lazy-seq-value?
  "A sequence that may still be unrealized (entering it could run code)."
  [x]
  (and (instance? clojure.lang.IPending x) (seq? x)))

(defn- realized-coll? [x]
  (and (coll? x) (not (lazy-seq-value? x))))

(defn- strings-in
  "Every string in `x`, at any depth of its realized collections."
  [x]
  (cond
    (string? x) [x]
    (secret? x) (strings-in @x)
    (map? x) (->> (concat (keys x) (vals x))
                  (mapcat strings-in))
    (realized-coll? x) (mapcat strings-in x)
    :else nil))

;;; revealing: replacing marked values with what they hold. Collections are
;;; rebuilt only when something inside them changed, so data without secrets
;;; comes back as the very same object.

(defn- update-changed-entries
  "Map or vector `coll` with `f` applied to each value. An entry is replaced
   only when f returns a different object."
  [coll f]
  (reduce-kv (fn [updated k v]
               (let [new-v (f v)]
                 (if (identical? v new-v) updated (assoc updated k new-v))))
             coll
             coll))

(defn- rebuild-if-changed
  "Set or list `coll` rebuilt with `rebuild` from `items` (its elements after
   a walk, in the same order), or `coll` itself when every item is the
   original object. Metadata is kept."
  [coll items rebuild]
  (if (every? true? (map identical? coll items))
    coll
    (with-meta (rebuild items) (meta coll))))

(defn- reveal-walk
  "`x` with every Secret replaced by its value, conjing each value into the
   volatile `found`. Lazy sequences are not entered (that would realize them)."
  [x found]
  (let [walk (fn [child] (reveal-walk child found))]
    (cond
      (secret? x) (let [value @x]
                    (vswap! found conj value)
                    value)
      (or (map? x) (vector? x)) (update-changed-entries x walk)
      (set? x) (rebuild-if-changed x (map walk x) (fn [items] (into (empty x) items)))
      (list? x) (rebuild-if-changed x (mapv walk x) (fn [items] (apply list items)))
      :else x)))

(defn reveal-all
  "Unwrap every marked value in `x` (at any depth of its maps, vectors, sets
   and lists; lazy sequences are left alone). Returns [revealed
   revealed-values], with x itself as `revealed` when nothing was marked."
  [x]
  (if-not @any-marked?
    [x []]
    (let [found (volatile! [])
          revealed (reveal-walk x found)]
      [revealed @found])))

(defn revealed-strings
  "The strings to hide for `values` that were revealed."
  [values]
  (->> values
       (mapcat strings-in)
       set))

(defn with-revealed
  "Call `thunk` (a function of no arguments) with the strings in `values`
   (revealed secrets) added to `*revealed*`, and return what it returns."
  [values thunk]
  (binding [*revealed* (into *revealed* (revealed-strings values))]
    (thunk)))

(defn scrub-with
  "Replace every occurrence of the `strings` (at least `min-scrub-length` long)
   in text `s` with <redacted>."
  [strings s]
  (if (or (empty? strings) (not (string? s)))
    s
    (->> strings
         (filter (fn [string] (>= (count string) min-scrub-length)))
         (sort-by (comp - count))
         (reduce (fn [text secret] (str/replace text secret (str redacted))) s))))

(defn scrub
  "`scrub-with` the strings currently in `*revealed*`."
  [s]
  (scrub-with *revealed* s))

(defn scrub-value
  "A string value with the revealed strings hidden: the <redacted> placeholder
   when it is one of them, otherwise the text with them replaced."
  ([s] (scrub-value *revealed* s))
  ([strings s]
   (cond
     (empty? strings) s
     (contains? strings s) redacted
     :else (scrub-with strings s))))

(defn scrub-data
  "`data` with revealed strings hidden at any depth (see `scrub-value`)."
  ([data] (scrub-data *revealed* data))
  ([strings data]
   (if (empty? strings)
     data
     (walk/postwalk (fn [form] (if (string? form) (scrub-value strings form) form)) data))))

(def ^:dynamic *secret-keys*
  "Keys whose values are redacted wherever bucket logs or prints data, in
   addition to any :secret-keys passed to `bucket.wrap/wrap`. Set it once for
   an app with `flag-keys!`, or scope it with `binding`."
  #{})

(defn flag-keys!
  "Globally flag `ks` as secret: their values are redacted wherever bucket logs
   or prints data. Returns the full set of flagged keys."
  [& ks]
  (alter-var-root #'*secret-keys* into ks))

(defn unflag-keys!
  "Remove `ks` from the global set of flagged secret keys."
  [& ks]
  (alter-var-root #'*secret-keys* (fn [flagged] (apply disj flagged ks))))

(defn redact-keys
  "Replace the value of every map entry whose key is in `ks` with `redacted`,
   at any depth of `data` (maps, records, vectors, lists, sets)."
  [data ks]
  (if (empty? ks)
    data
    (walk/postwalk (fn [x]
                     (if (and (map-entry? x) (contains? ks (key x)))
                       (clojure.lang.MapEntry. (key x) redacted)
                       x))
                   data)))

(defn hide-secret
  "`form` ready to print: a marked Secret becomes the <redacted> placeholder, a
   string has the `revealed` strings hidden (see `scrub-value`), anything else
   is returned unchanged."
  [revealed form]
  (cond
    (secret? form) redacted
    (and (string? form) (seq revealed)) (scrub-value revealed form)
    :else form))

(defn redact
  "Prepare `data` for logging or printing: redact flagged keys (the global
   `*secret-keys*` plus `extra-keys`) and replace marked Secrets with the
   <redacted> placeholder (so serializers that bypass print-method, like JSON,
   don't see the value either)."
  ([data] (redact data #{}))
  ([data extra-keys]
   (let [revealed *revealed*]
     (-> (walk/postwalk (fn [form] (hide-secret revealed form)) data)
         (redact-keys (into *secret-keys* extra-keys))))))

(def sensitive-patterns
  "What `likely-secret?` looks for:
   - :exact-matches         the whole text, lower-cased
   - :contains              substrings of the lower-cased text
   - :word-boundaries       whole words in the lower-cased text
   - :compound-patterns     regexes, matched ignoring case
   - :url-with-credentials  a URL with user:password@"
  {:exact-matches #{"confidential" "encrypted" "hash" "pin"}
   :contains ["api" "auth" "cert" "cipher" "cred" "key" "pass" "pw" "secret" "sha" "signature" "token"]
   :word-boundaries ["pin" "sec" "sig"]
   :compound-patterns ["api.*key" "api.*val" "key.*val"]
   :url-with-credentials #"(http|https):\/\/.*:(.*)@"})

(defn contains-word?
  "True when regex `word` matches in `text` as a whole word: not directly
   preceded or followed by a letter or digit. Case-sensitive."
  [text word]
  (-> (str "(?<![a-zA-Z0-9])" word "(?![a-zA-Z0-9])")
      re-pattern
      (re-find text)
      boolean))

(defn matches-ignoring-case?
  "True when regex `pattern` matches somewhere in `text`, ignoring case."
  [text pattern]
  (-> (str "(?i)" pattern)
      re-pattern
      (re-find text)
      boolean))

(defn likely-secret?
  "Check if a string likely contains sensitive information."
  [input]
  (let [lower-input (str/lower-case input)
        {:keys [exact-matches contains word-boundaries compound-patterns url-with-credentials]}
        sensitive-patterns]
    (boolean
     (or (contains? exact-matches lower-input)
         (some (partial str/includes? lower-input) contains)
         (some (partial contains-word? lower-input) word-boundaries)
         (some (partial matches-ignoring-case? input) compound-patterns)
         (re-find url-with-credentials input)))))
