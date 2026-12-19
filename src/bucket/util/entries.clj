(ns bucket.util.entries
  "Functions of a vector of entries, log or error entries alike: the log
   functions of bucket.log and the error functions of bucket.error are built
   from these."
  (:require [bucket.opts :as opts]))

(defn pipeline
  "One function of the entries from `parts` (functions of the entries), run
   left to right."
  [& parts]
  (fn [entries]
    (reduce (fn [shown part] (part shown)) (vec entries) parts)))

(defn each
  "A function of the entries from `f`, a function of one entry returning the
   entry to keep (changed or not), or nil to leave it out."
  [f]
  (fn [entries]
    (into [] (keep f) entries)))

(defn without
  "A function of the entries leaving out those whose :kind is one of
   `left-out`, each checked to be one of `kinds` (`op` names the caller)."
  [op kinds left-out]
  (doseq [kind left-out]
    (opts/check-choice! op :kind kinds kind))
  (let [left-out? (set left-out)]
    (each (fn [entry]
            (when-not (left-out? (:kind entry)) entry)))))
