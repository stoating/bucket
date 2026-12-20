(ns bucket.log.secret.hide
  "Hiding secrets in text and data: revealed strings replaced
   (`scrub-with`, `scrub-value`, `scrub-data`), flagged keys' values
   redacted (`redact-keys`), marked values printed as the placeholder
   (`hide-secret`). Used by bucket.log.secret."
  (:require [bucket.log.secret.marked :as marked]
            [clojure.string :as str]
            [clojure.walk :as walk]))

(def min-scrub-length
  "Revealed strings shorter than this are only hidden where they appear as a
   whole value, not inside other text (hiding every \"ab\" in every log line
   would garble the logs)."
  4)

(defn scrub-with
  "Replace every occurrence of the `strings` (at least `min-scrub-length` long)
   in text `s` with <redacted>."
  {:malli/schema [:=> [:cat [:set :string] :any] :any]}
  [strings s]
  (if (or (empty? strings) (not (string? s)))
    s
    (->> strings
         (filter (fn [string] (>= (count string) min-scrub-length)))
         (sort-by (comp - count))
         (reduce (fn [text secret] (str/replace text secret (str marked/redacted))) s))))

(defn scrub-value
  "A string value with the revealed `strings` hidden: the <redacted>
   placeholder when it is one of them, otherwise the text with them replaced."
  {:malli/schema [:=> [:cat [:set :string] :any] :any]}
  [strings s]
  (cond
    (empty? strings) s
    (contains? strings s) marked/redacted
    :else (scrub-with strings s)))

(defn scrub-data
  "`data` with the revealed `strings` hidden at any depth (see `scrub-value`)."
  {:malli/schema [:=> [:cat [:set :string] :any] :any]}
  [strings data]
  (if (empty? strings)
    data
    (walk/postwalk (fn [form] (if (string? form) (scrub-value strings form) form)) data)))

(defn redact-keys
  "Replace the value of every map entry whose key is in `ks` with `redacted`,
   at any depth of `data` (maps, records, vectors, lists, sets)."
  {:malli/schema [:=> [:cat :any [:set :any]] :any]}
  [data ks]
  (if (empty? ks)
    data
    (walk/postwalk (fn [x]
                     (if (and (map-entry? x) (contains? ks (key x)))
                       (clojure.lang.MapEntry. (key x) marked/redacted)
                       x))
                   data)))

(defn hide-secret
  "`form` ready to print: a marked Secret becomes the <redacted> placeholder, a
   string has the `revealed` strings hidden (see `scrub-value`), anything else
   is returned unchanged."
  {:malli/schema [:=> [:cat [:set :string] :any] :any]}
  [revealed form]
  (cond
    (marked/secret? form) marked/redacted
    (and (string? form) (seq revealed)) (scrub-value revealed form)
    :else form))
