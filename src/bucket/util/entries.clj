(ns bucket.util.entries
  "Functions of a vector of entries, log or error alike: what log and error functions are built from."
  (:require [bucket.types :refer [EntriesFn]]
            [bucket.opts :as opts]))

(defn of
  "The `k` entries (:logs or :errors) of `sink`: a bucket's, else the sink itself (a vector, or nil)."
  {:malli/schema [:=> [:cat [:enum :logs :errors] :any] :any]}
  [k sink]
  (if (map? sink)
    (get sink k)
    sink))

(defn with
  "`sink` holding `entries` as its `k` entries: a bucket with them replaced, else the entries."
  {:malli/schema [:=> [:cat [:enum :logs :errors] :any [:sequential :map]] :any]}
  [k sink entries]
  (if (map? sink)
    (assoc sink k entries)
    entries))

(defn pipeline
  "One function of the entries running `parts` left to right."
  {:malli/schema [:=> [:cat [:* EntriesFn]] EntriesFn]}
  [& parts]
  (fn [entries]
    (reduce (fn [shown part] (part shown)) (vec entries) parts)))

(defn each
  "A function of the entries from `f` of one entry, returning it (changed) or nil to drop it."
  {:malli/schema [:=> [:cat [:=> [:cat :map] [:maybe :map]]] EntriesFn]}
  [f]
  (fn [entries]
    (into [] (keep f) entries)))

(defn without
  "A function of the entries dropping the `left-out` kinds, each checked against `kinds`."
  {:malli/schema [:=> [:cat :string coll? coll?] EntriesFn]}
  [op kinds left-out]
  (doseq [kind left-out]
    (opts/check-choice! op :kind kinds kind))
  (let [left-out? (set left-out)]
    (each (fn [entry]
            (when-not (left-out? (:kind entry)) entry)))))
