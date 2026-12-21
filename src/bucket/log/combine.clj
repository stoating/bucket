(ns bucket.log.combine
  "Several buckets' logs combined into one vector: the functions :logs-fn
   takes (gather, gather-with, pour-in, bucketize, wrap), each called with
   the buckets' log vectors in order. bucket.log/combine and
   bucket.log/chronological are these."
  (:require [bucket.types :refer [LogEntry Logs]]))

(defn- shared-length
  "How many entries `logs` and `earlier` have in common at the start."
  {:malli/schema [:=> [:cat [:vector LogEntry] [:vector LogEntry]] nat-int?]}
  [logs earlier]
  (->> (map = logs earlier)
       (take-while true?)
       count))

(defn- append
  "`logs` added to the combined entries, without the longest prefix it shares
   with a log vector added before (history from a common parent)."
  {:malli/schema [:=> [:cat [:map [:combined Logs] [:earlier [:vector [:vector LogEntry]]]]
                       [:sequential LogEntry]]
                  [:map [:combined Logs] [:earlier [:vector [:vector LogEntry]]]]]}
  [{:keys [combined earlier]} logs]
  (let [logs (vec logs)
        shared (reduce max 0 (map (partial shared-length logs) earlier))]
    {:combined (into combined (subvec logs shared))
     :earlier (conj earlier logs)}))

(defn combine
  "Every log vector's entries, in order. History the buckets share (the
   longest run of the same entries at the start of a vector and of one
   before it, as when buckets come from one parent) is kept once, where it
   first appears."
  {:malli/schema [:=> [:cat [:* [:sequential LogEntry]]] Logs]}
  [& log-vectors]
  (:combined (reduce append {:combined [] :earlier []} log-vectors)))

(defn chronological
  "`combine`, then sorted by :time (stable)."
  {:malli/schema [:=> [:cat [:* [:sequential LogEntry]]] Logs]}
  [& log-vectors]
  (vec (sort-by :time (apply combine log-vectors))))
