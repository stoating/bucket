(ns bucket.core.strategy
  "How :meta, :logs and :errors from several buckets are combined.

   Every strategy option accepts a keyword or a function that receives the
   collection of inputs (in order) and returns the combined result.

   Meta (inputs: the buckets' :meta maps)
   - :merge       (default) merge all, later buckets win on conflicting keys
   - :take-first  meta of the first bucket
   - :take-last   meta of the last bucket
   - [:take-if p] meta of the first bucket whose meta satisfies predicate p
   - (fn [metas] ...)

   Logs (inputs: each bucket's log vector, entries tagged with :bucket)
   - :concat        (default) every bucket's full logs, in bucket order. History
                    shared by buckets derived from one another (the same
                    entries, as a common prefix) is included once
   - :chronological :concat, then sorted by :time (stable)
   - :take-first    logs of the first bucket only
   - :take-last     logs of the last bucket only
   - :drop          no logs
   - [:keep-if p]   :concat, keeping only entries that satisfy predicate p,
                    e.g. [:keep-if (fn [entry] (= :error (:level entry)))]
   - (fn [log-vectors] ...)

   Errors (inputs: each bucket's error vector, entries tagged with :bucket)
   - :collect     (default) every error from every bucket
   - :take-first  errors of the first failing bucket only
   - (fn [error-vectors] ...)"
  (:require [bucket.opts :as opts]))

(def meta-choices
  "Named :meta strategies (:take-if is written [:take-if pred])."
  [:merge :take-first :take-last :take-if])

(def log-choices
  "Named :logs strategies (:keep-if is written [:keep-if pred])."
  [:concat :chronological :take-first :take-last :drop :keep-if])

(def error-choices
  "Named :errors strategies."
  [:collect :take-first])

(defn- tagged-pred? [tag s]
  (and (vector? s) (= tag (first s)) (ifn? (second s)) (= 2 (count s))))

(defn- take-if? [s] (tagged-pred? :take-if s))

(defn- keep-if? [s] (tagged-pred? :keep-if s))

(defn check-meta!
  "Throw unless `s` is a valid :meta strategy (see namespace doc), or one of
   `extra-choices`, the caller's own named strategies (pour-in's :snapshot)."
  ([fn-name s]
   (check-meta! fn-name s []))
  ([fn-name s extra-choices]
   (opts/check-choice! fn-name :meta (concat (remove #{:take-if} meta-choices) extra-choices) s
                       (fn [s] (or (fn? s) (take-if? s))) "[:take-if pred], or a function")))

(defn check-logs!
  "Throw unless `s` is a valid :logs strategy (see namespace doc)."
  [fn-name s]
  (opts/check-choice! fn-name :logs (remove #{:keep-if} log-choices) s
                      (fn [s] (or (fn? s) (keep-if? s))) "[:keep-if pred], or a function"))

(defn check-errors!
  "Throw unless `s` is a valid :errors strategy (see namespace doc)."
  [fn-name s]
  (opts/check-choice! fn-name :errors error-choices s fn? "a function"))

(defn combine-meta
  "Combine the buckets' meta maps `metas` (in order) per :meta `strategy`.
   Always returns a map."
  [strategy metas]
  (let [metas (vec metas)]
    (cond
      (fn? strategy) (strategy metas)
      (take-if? strategy) (or (->> metas
                                   (filter (second strategy))
                                   first)
                              {})
      :else (case strategy
              :merge (apply merge {} metas)
              :take-first (or (first metas) {})
              :take-last (or (peek metas) {})))))

(defn append-logs
  "Append `logs` to `acc`, skipping a prefix that `acc` already holds. Buckets
   derived from one another (b2 = (pass b1 ...)) share their early history."
  [acc logs]
  (let [logs (vec logs)
        n (count acc)
        m (count logs)]
    (cond
      (and (>= m n) (= acc (subvec logs 0 n))) logs
      (and (< m n) (= logs (subvec acc 0 m))) acc
      :else (into acc logs))))

(defn combine-logs
  "Combine the buckets' log vectors `log-vecs` (in order) per :logs
   `strategy`. Returns a vector."
  [strategy log-vecs]
  (let [log-vecs (vec log-vecs)]
    (vec
     (cond
       (fn? strategy) (strategy log-vecs)
       (keep-if? strategy) (->> log-vecs
                                (reduce append-logs [])
                                (filter (second strategy)))
       :else (case strategy
               :concat (reduce append-logs [] log-vecs)
               :chronological (->> log-vecs
                                   (reduce append-logs [])
                                   (sort-by :time))
               :take-first (first log-vecs)
               :take-last (peek log-vecs)
               :drop [])))))

(defn combine-errors
  "Combine the buckets' error vectors `error-vecs` (in order) per :errors
   `strategy`. Returns a vector."
  [strategy error-vecs]
  (let [error-vecs (vec error-vecs)]
    (vec
     (if (fn? strategy)
       (strategy error-vecs)
       (case strategy
         :collect (apply concat error-vecs)
         :take-first (->> error-vecs
                          (filter seq)
                          first))))))
