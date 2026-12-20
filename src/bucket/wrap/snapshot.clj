(ns bucket.wrap.snapshot
  "What a recorded entry keeps of a value: a copy (whole, or cut to a
   recording function's limits), mutable values frozen as they are now,
   secrets redacted. The bottom of bucket.wrap: nothing printing an entry
   later can leak a secret or see a later state."
  (:require [bucket.types :refer [Limits Thrown]]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [clojure.walk :as walk]))

(def ^:private reference-tags
  "The tag a reference type is recorded with, in front of its value."
  [[clojure.lang.Atom 'atom]
   [clojure.lang.Ref 'ref]
   [clojure.lang.Agent 'agent]])

(defn- reference-tag
  "The tag `x` is recorded with when it is a reference type, else nil."
  {:malli/schema [:=> [:cat :any] [:maybe :symbol]]}
  [x]
  (if (volatile? x)
    'volatile
    (some (fn [[reference-class tag]] (when (instance? reference-class x) tag))
          reference-tags)))

(defn- array?
  {:malli/schema [:=> [:cat :any] :boolean]}
 
  [x]
  (and (some? x) (.isArray (class x))))

(declare snapshot)

(defn- frozen
  "A mutable value as it is now: #atom {:n 1}, an array as a vector, a StringBuilder as its text."
  {:malli/schema [:=> [:cat [:maybe Limits] :any] :any]}
  [limits x]
  (cond
    (reference-tag x)           (tagged-literal (reference-tag x) (snapshot @x limits))
    (array? x)                  (snapshot (vec x) limits)
    (instance? StringBuilder x) (str x)
    :else                       x))

(defn- copied
  "A copy of `value`: whole, or cut to a recording function's `limits`."
  {:malli/schema [:=> [:cat :any [:maybe Limits]] :any]}
  [value limits]
  (let [resolved (limit/resolve-limits)]
    (if (nil? limits)
      (limit/kept value resolved)
      (limit/limit value (merge (select-keys resolved [:realize]) limits)))))

(defn snapshot
  "`value` as a log entry keeps it: copied, mutable values frozen, secrets
   redacted, so nothing printing it later can leak one or see a later state.
   May throw while realizing."
  {:malli/schema [:function
                 [:=> [:cat :any] :any]
                 [:=> [:cat :any [:maybe Limits]] :any]]}
  ([value] (snapshot value nil))
  ([value limits]
   (->> (copied value limits)
        (walk/postwalk (partial frozen limits))
        secret/redact
        secret/redact-likely)))

(defn unloggable
  "The class name of `failure`, as an entry's :unloggable says it."
  {:malli/schema [:=> [:cat Thrown] :string]}
  [failure]
  (-> failure class .getSimpleName))
