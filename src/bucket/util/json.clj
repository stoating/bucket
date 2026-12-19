(ns bucket.util.json
  "JSON text for exported and serialized data. Written with cheshire, which
   babashka includes, so bucket loads there too."
  (:require [cheshire.core :as cheshire]))

(defn- json-native?
  "True for values cheshire writes as they are: nil, strings, numbers,
   booleans, keywords, symbols, characters, collections, UUIDs and Dates."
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
  "The map `m` with each value made `encodable`, its keys in their order
   (replacing the value of a key that is there keeps the map's order)."
  [m]
  (reduce-kv (fn [updated k v] (assoc updated k (encodable v)))
             m
             m))

(defn- encodable
  "`x` with every value cheshire can't write replaced by its string: a
   java.time value becomes its ISO-8601 text, an exception its class and
   message. Maps keep their key order, so the JSON fields come out in it."
  [x]
  (cond
    (map? x)         (encodable-values x)
    (seq? x)         (map encodable x)
    (coll? x)        (into (empty x) (map encodable) x)
    (json-native? x) x
    :else            (str x)))

(defn write-string
  "`x` as a JSON string. Values JSON has no type for are written as their
   string (see `encodable`) rather than failing."
  [x]
  (-> x
      encodable
      cheshire/generate-string))
