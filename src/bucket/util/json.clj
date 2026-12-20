(ns bucket.util.json
  "JSON text, written with cheshire, which babashka includes."
  (:require [cheshire.core :as cheshire]))

(defn- json-native?
  "True for values cheshire writes as they are."
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (or (nil? x)
      (string? x)
      (number? x)
      (boolean? x)
      (keyword? x)
      (symbol? x)
      (char? x)
      (coll? x)
      (uuid? x)
      (instance? java.util.Date x)))

(declare encodable)

(defn- encodable-values
  "Map `m` with each value `encodable`, keeping its key order."
  {:malli/schema [:=> [:cat :map] :map]}
  [m]
  (reduce-kv (fn [updated k v] (assoc updated k (encodable v)))
             m
             m))

(defn- encodable
  "`x` with what cheshire can't write as its string; maps keep their key order."
  {:malli/schema [:=> [:cat :any] :any]}
  [x]
  (cond
    (map? x)         (encodable-values x)
    (seq? x)         (map encodable x)
    (coll? x)        (into (empty x) (map encodable) x)
    (json-native? x) x
    :else            (str x)))

(defn write-string
  "`x` as a JSON string, values JSON has no type for written as their string."
  {:malli/schema [:=> [:cat :any] :string]}
  [x]
  (-> x
      encodable
      cheshire/generate-string))
