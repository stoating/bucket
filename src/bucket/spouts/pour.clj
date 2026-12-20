(ns bucket.spouts.pour
  "How `bucket.spouts/pour-in` combines two values.

   Pouring treats the from-bucket as the older side and the to-bucket as the
   newer one (the result continues the to-bucket), so where values conflict the
   to-value wins and ordered results put the from-value first.

   With :type :auto (the default), the `Pour` protocol picks the
   combination from the from-value's type:

   | from-value  | to-value    | result                                  |
   |-------------|-------------|-----------------------------------------|
   | nil         | anything    | to-value                                |
   | anything    | nil         | from-value (functions: called with nil) |
   | function    | anything    | (from-value to-value)                   |
   | map         | map         | (merge from-value to-value)             |
   | sequential  | sequential  | from-value's items, then to-value's     |
   | set         | set         | union                                   |
   | otherwise               | | [from-value to-value]                   |

   Extend `Pour` to teach :auto about your own types:

   ```clojure
   (extend-protocol bucket.spouts.pour/Pour
     my.app.Money
     (pour-value [from to] (money+ from to)))
   ```"
  (:require [bucket.types :refer [Bucket MetaFn PourType]]))

(defprotocol Pour
  "How :type :auto combines a from-value with a to-value, by the from-value's type. Extend it for yours."
  (pour-value [from-value to-value]
    "Combine `from-value` (older) with `to-value` (newer) for :type :auto."))

(extend-protocol Pour
  nil
  (pour-value [_ to] to)

  clojure.lang.Fn
  (pour-value [f to] (f to))

  clojure.lang.IPersistentMap
  (pour-value [from to]
    (cond (nil? to) from
          (map? to) (merge from to)
          :else [from to]))

  clojure.lang.IPersistentSet
  (pour-value [from to]
    (cond (nil? to) from
          (set? to) (into from to)
          :else [from to]))

  clojure.lang.Sequential
  (pour-value [from to]
    (cond (nil? to) from
          (sequential? to) (vec (concat from to))
          :else [from to]))

  Object
  (pour-value [from to]
    (if (nil? to) from [from to])))

(def pour-types
  "pour-in's named :type values; a function (fn [from to]) also works."
  [:auto :stir-in :gather :drop])

(defn combine
  "Two values combined per `pour-type`: :auto, :stir-in, :gather, :drop or a function."
  {:malli/schema [:=> [:cat PourType :any :any] :any]}
  [pour-type from to]
  (cond
    (fn? pour-type) (pour-type from to)
    :else (case pour-type
            :auto (pour-value from to)
            :stir-in (from to)
            :gather [from to]
            :drop to)))

(defn snapshot
  "The :meta-fn :snapshot? true stands for: to's meta, with `from-bucket`'s
   added under :previous-buckets {from-id from-meta}."
  {:malli/schema [:=> [:cat Bucket] MetaFn]}
  [from-bucket]
  (fn [_from-meta to-meta]
    (update to-meta :previous-buckets (fnil conj [])
            {(:id from-bucket) (or (:meta from-bucket) {})})))
