(ns bucket.util.entries
  "Functions of a vector of entries, log or error alike: what log and error functions are built from."
  (:require [bucket.opts :as opts]))

(defn pipeline
  "One function of the entries running `parts` left to right."
  [& parts]
  (fn [entries]
    (reduce (fn [shown part] (part shown)) (vec entries) parts)))

(defn each
  "A function of the entries from `f` of one entry, returning it (changed) or nil to drop it."
  [f]
  (fn [entries]
    (into [] (keep f) entries)))

(defn without
  "A function of the entries dropping the `left-out` kinds, each checked against `kinds`."
  [op kinds left-out]
  (doseq [kind left-out]
    (opts/check-choice! op :kind kinds kind))
  (let [left-out? (set left-out)]
    (each (fn [entry]
            (when-not (left-out? (:kind entry)) entry)))))
