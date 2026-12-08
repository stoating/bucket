(ns bucket.log.secret
  (:require [clojure.string :as str]
            [clojure.walk :as walk]))

(def ^:dynamic *secret-keys*
  "Keys whose values are always redacted from logged arguments, in addition to
   any :secret-keys passed to `bucket.wrap/wrap`. Set it once for an app with
   `flag-keys!`, or scope it with `binding`."
  #{})

(def redacted
  "Placeholder logged in place of a flagged value. A symbol, so it prints
   without quotes: {:db-url <redacted>}."
  '<redacted>)

(defn flag-keys!
  "Globally flag `ks` as secret: their values are redacted wherever arguments
   are logged. Returns the full set of flagged keys."
  [& ks]
  (alter-var-root #'*secret-keys* into ks))

(defn unflag-keys!
  "Remove `ks` from the global set of flagged secret keys."
  [& ks]
  (alter-var-root #'*secret-keys* #(apply disj % ks)))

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

(def sensitive-patterns
  {:exact-matches #{"confidential" "encrypted" "hash" "pin"}
   :contains ["api" "auth" "cert" "cipher" "cred" "key" "pass" "pw" "secret" "sha" "signature" "token"]
   :word-boundaries ["pin" "sec" "sig"]
   :compound-patterns ["api.*key" "api.*val" "key.*val"]
   :url-with-credentials #"(http|https):\/\/.*:(.*)@"})

(defn likely-secret?
  "Check if a string likely contains sensitive information."
  [input]
  (let [lower-input (str/lower-case input)]
    (or
     (contains? (:exact-matches sensitive-patterns) lower-input)
     (some #(str/includes? lower-input %)
           (:contains sensitive-patterns))
     (boolean (some #(re-find (re-pattern (str "(?<![a-zA-Z0-9])" % "(?![a-zA-Z0-9])")) lower-input)
                    (:word-boundaries sensitive-patterns)))
     (some #(re-find (re-pattern (str "(?i)" %)) input)
           (:compound-patterns sensitive-patterns))
     (boolean (re-find (:url-with-credentials sensitive-patterns) input)))))
