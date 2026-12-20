(ns bucket.core.strategy
  "How the :meta, :logs and :errors of several buckets are combined: by a
   function the caller gives, called with the buckets' metas (log vectors,
   error vectors) in order, returning the combined one (nil gives an empty
   one). Log and error entries arrive tagged with their bucket's :bucket.
   - :meta-fn    default clojure.core/merge: later metas win on conflicting
                 keys; (fn [m & _] m) keeps the first
   - :logs-fn    default bucket.log/combine: every bucket's logs in order,
                 shared history once; bucket.log/chronological sorts them by
                 :time; (constantly []) drops them
   - :errors-fn  default clojure.core/concat: every bucket's errors;
                 (fn [& es] (first (filter seq es))) keeps the first failing
                 bucket's"
  (:require [bucket.types :refer [AnyFn Bucket Combined Id Strategies]]
            [bucket.core.type :as type]
            [bucket.log.combine :as log-combine]))

(def defaults
  "The combining functions used when none is given."
  {:meta-fn merge
   :logs-fn log-combine/combine
   :errors-fn concat})

(defn combine
  "`parts` (metas, log vectors or error vectors) combined by `f`, called
   with them in order, into `empty`: always a map ({}) or a vector ([])."
  {:malli/schema [:=> [:cat AnyFn [:or :map [:vector :any]] [:sequential :any]] [:or :map [:vector :any]]]}
  [f empty parts]
  (into empty (apply f parts)))

(defn combine-buckets
  "The :meta, :logs and :errors of `buckets` combined by `strategies` (the
   defaults for those not given); entries tagged with the id of the bucket
   they came from, except the bucket `own-id` names."
  {:malli/schema [:=> [:cat [:maybe Strategies] [:maybe Id] [:sequential Bucket]] Combined]}
  [strategies own-id buckets]
  (let [strategy (fn [k] (or (get strategies k) (get defaults k)))
        entries (fn [k] (map (partial type/tagged-entries k own-id) buckets))]
    {:meta (combine (strategy :meta-fn) {} (map :meta buckets))
     :logs (combine (strategy :logs-fn) [] (entries :logs))
     :errors (combine (strategy :errors-fn) [] (entries :errors))}))
