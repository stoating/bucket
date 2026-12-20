(ns bucket.log.secret.likely
  "What likely is a secret, though nobody marked it: text that looks
   sensitive (`likely-secret?`), keys named like a secret (`secret-name?`)
   and secrets in text (passwords in URLs, password=..., Bearer ...),
   and one form of the walk that redacts them (`hide-likely`). Used by
   bucket.log.secret."
  (:require [bucket.log.secret.marked :as marked]
            [clojure.string :as str]))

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
  {:malli/schema [:=> [:cat :string :string] :boolean]}
  [text word]
  (-> (str "(?<![a-zA-Z0-9])" word "(?![a-zA-Z0-9])")
      re-pattern
      (re-find text)
      boolean))

(defn matches-ignoring-case?
  "True when regex `pattern` matches somewhere in `text`, ignoring case."
  {:malli/schema [:=> [:cat :string :string] :boolean]}
  [text pattern]
  (-> (str "(?i)" pattern)
      re-pattern
      (re-find text)
      boolean))

(defn likely-secret?
  "Check if a string likely contains sensitive information."
  {:malli/schema [:=> [:cat :string] :boolean]}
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

(def secret-words
  "Words that make a key's name look like it names a secret."
  #{"password" "passwd" "passphrase" "pwd" "pw" "secret" "token" "credential" "credentials"
    "auth" "authorization" "cookie" "apikey"})

(def secret-word-pairs
  "Two words in a row that make a key's name look like it names a secret."
  #{["api" "key"] ["private" "key"] ["access" "key"] ["session" "id"]})

(def describing-words
  "Last words that make a secret-looking name name something about the
   secret rather than the secret: :credential-source, :token-count."
  #{"source" "from" "count" "length" "size" "type" "kind" "name" "path" "file"
    "env" "var" "ref" "reference" "url"})

(defn- name-text
  "The name of a keyword, symbol or string key; nil for any other key."
  {:malli/schema [:=> [:cat :any] [:maybe :string]]}
  [k]
  (cond
    (string? k) k
    (or (keyword? k) (symbol? k)) (name k)
    :else nil))

(defn name-words
  "The lower-case words of a key's name: :api-key, :apiKey and \"API_KEY\" all
   give (\"api\" \"key\")."
  {:malli/schema [:=> [:cat :any] [:sequential :string]]}
  [k]
  (let [text (or (name-text k) "")]
    (->> (str/replace text #"([a-z0-9])([A-Z])" "$1 $2")
         (re-seq #"[A-Za-z0-9]+")
         (map str/lower-case))))

(defn secret-name?
  "Does key `k` look like it names a secret? True when a word of its name is
   one of `secret-words` (:password, :auth-token, \"Authorization\") or two
   words in a row are one of `secret-word-pairs` (:api-key, :privateKey),
   unless its last word is one of `describing-words` (:token-count)."
  {:malli/schema [:=> [:cat :any] :boolean]}
  [k]
  (let [words (name-words k)]
    (boolean
     (and (not (describing-words (last words)))
          (or (some secret-words words)
              (some secret-word-pairs (map vector words (rest words))))))))

(defn- hide-secret-entries
  "Map `m` with the value of every secret-looking key redacted."
  {:malli/schema [:=> [:cat :map] :map]}
  [m]
  (reduce (fn [hidden k]
            (if (secret-name? k) (assoc hidden k marked/redacted) hidden))
          m
          (keys m)))

(defn- secret-argument?
  "Is `item` the value of a keyword argument (`previous`) named like a secret?"
  {:malli/schema [:=> [:cat :any :any] :boolean]}
  [previous item]
  (and (keyword? previous)
       (secret-name? previous)
       (not (keyword? item))))

(defn- hide-secret-arguments
  "The items with each value after a secret-looking keyword redacted."
  {:malli/schema [:=> [:cat [:sequential :any]] [:vector :any]]}
  [items]
  (mapv (fn [previous item] (if (secret-argument? previous item) marked/redacted item))
        (cons nil items)
        items))

(def url-password
  "The password in a URL with credentials: the text between user: and @."
  #"(?i)\b([a-z][a-z0-9+.-]*://[^/\s:@]*):[^@\s/]+@")

(def assigned-secret
  "A secret given a value in text: password=hunter2, Token: abc, pwd=x;,
   \"api_key\": \"k\"."
  #"(?i)\b(password|passwd|passphrase|pwd|pw|secret|token|api[-_]?key|access[-_]?key|private[-_]?key)(['\"]?\s*[=:]\s*['\"]?)[^\s;&,'\"]+")

(def credentials-scheme
  "The credentials after an HTTP authorization scheme: Bearer abc, Basic abc=."
  #"(?i)\b(Bearer|Basic)\s+[A-Za-z0-9._~+/=-]+")

(defn hide-url-password
  "Text `s` with the password of every URL in it redacted:
   https://ann:<redacted>@example.com."
  {:malli/schema [:=> [:cat :string] :string]}
  [s]
  (str/replace s url-password (str "$1:" marked/redacted "@")))

(defn hide-secret-text
  "Text `s` with what looks like a secret in it redacted: the passwords in
   URLs (`hide-url-password`), values given to secret names
   (password=<redacted>) and HTTP credentials (Bearer <redacted>)."
  {:malli/schema [:=> [:cat :string] :string]}
  [s]
  (-> s
      hide-url-password
      (str/replace assigned-secret (str "$1$2" marked/redacted))
      (str/replace credentials-scheme (str "$1 " marked/redacted))))

(defn hide-likely
  "One form of `redact-likely`'s walk, with its parts already walked."
  {:malli/schema [:=> [:cat :any] :any]}
  [form]
  (cond
    (map? form) (hide-secret-entries form)
    (map-entry? form) form
    (vector? form) (with-meta (hide-secret-arguments form) (meta form))
    (seq? form) (with-meta (apply list (hide-secret-arguments form)) (meta form))
    (string? form) (hide-secret-text form)
    :else form))
