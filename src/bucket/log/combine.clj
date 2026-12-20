(ns bucket.log.combine
  "Several buckets' logs combined into one vector: the functions :logs-fn
   takes (gather, gather-with, pour-in, bucketize, wrap), each called with
   the buckets' log vectors in order. bucket.log/combine and
   bucket.log/chronological are these."
  (:require [bucket.types :refer [LogEntry Logs]]))

(defn- append
  "`logs` appended to `acc`, skipping a prefix `acc` already holds (shared history)."
  {:malli/schema [:=> [:cat Logs [:sequential LogEntry]] Logs]}
  [acc logs]
  (let [logs (vec logs)
        n (count acc)
        m (count logs)]
    (cond
      (and (>= m n) (= acc (subvec logs 0 n))) logs
      (and (< m n) (= logs (subvec acc 0 m))) acc
      :else (into acc logs))))

(defn combine
  "Every log vector's entries, in order; history the buckets share (the same
   entries, as a common prefix, from buckets derived from one another) once."
  {:malli/schema [:=> [:cat [:* [:sequential LogEntry]]] Logs]}
  [& log-vectors]
  (reduce append [] log-vectors))

(defn chronological
  "`combine`, then sorted by :time (stable)."
  {:malli/schema [:=> [:cat [:* [:sequential LogEntry]]] Logs]}
  [& log-vectors]
  (vec (sort-by :time (apply combine log-vectors))))
