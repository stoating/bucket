(ns bucket.log.secret.reveal
  "Revealing: replacing marked values with what they hold, at any depth of
   maps, vectors, sets and lists (`reveal-walk`), and finding the strings
   they held (`strings-in`). Collections are rebuilt only when something
   inside them changed, so data without secrets comes back as the very
   same object. Used by bucket.log.secret/reveal-all."
  (:require [bucket.log.secret.marked :as marked]))

(defn- lazy-seq-value?
  "A sequence that may still be unrealized (entering it could run code)."
  [x]
  (and (instance? clojure.lang.IPending x) (seq? x)))

(defn- realized-coll? [x]
  (and (coll? x) (not (lazy-seq-value? x))))

(defn strings-in
  "Every string in `x`, at any depth of its realized collections."
  [x]
  (cond
    (string? x) [x]
    (marked/secret? x) (strings-in @x)
    (map? x) (->> (concat (keys x) (vals x))
                  (mapcat strings-in))
    (realized-coll? x) (mapcat strings-in x)
    :else nil))

(defn- update-changed-entries
  "Map or vector `coll` with `f` on each value, replacing only entries f changed."
  [coll f]
  (reduce-kv (fn [updated k v]
               (let [new-v (f v)]
                 (if (identical? v new-v) updated (assoc updated k new-v))))
             coll
             coll))

(defn- rebuild-if-changed
  "Set or list `coll` rebuilt from `items` when any changed, else `coll` itself."
  [coll items rebuild]
  (if (every? true? (map identical? coll items))
    coll
    (with-meta (rebuild items) (meta coll))))

(defn reveal-walk
  "`x` with each Secret replaced by its value, collected in `found`. Lazy seqs aren't entered."
  [x found]
  (let [walk (fn [child] (reveal-walk child found))]
    (cond
      (marked/secret? x) (let [value @x]
                    (vswap! found conj value)
                    value)
      (or (map? x) (vector? x)) (update-changed-entries x walk)
      (set? x) (rebuild-if-changed x (map walk x) (fn [items] (into (empty x) items)))
      (list? x) (rebuild-if-changed x (mapv walk x) (fn [items] (apply list items)))
      :else x)))
