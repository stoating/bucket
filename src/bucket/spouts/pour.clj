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
  (:require [bucket.core.strategy :as strategy]))

(defprotocol Pour
  "How :type :auto combines a from-value with a to-value, dispatched on
   the from-value's type (see the namespace doc's table). Extend it for your
   own types."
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
  "Named pour types for pour-in's :type option, which also accepts (fn [from-value to-value] ...)."
  [:auto :stir-in :gather :drop])

(defn combine
  "Combine two values per `pour-type`:
   - :auto     the `Pour` protocol (see namespace doc)
   - :stir-in  (from-value to-value): from-value must be a function
   - :gather   [from-value to-value]
   - :drop     to-value
   - a function (f from-value to-value)"
  [pour-type from to]
  (cond
    (fn? pour-type) (pour-type from to)
    :else (case pour-type
            :auto (pour-value from to)
            :stir-in (from to)
            :gather [from to]
            :drop to)))

(defn snapshot-meta
  "Meta for a :snapshot pour: the to-bucket's meta, with the from-bucket's meta
   appended under :previous-buckets as {from-id from-meta}."
  [from-bucket to-bucket]
  (-> (or (:meta to-bucket) {})
      (update :previous-buckets (fnil conj [])
              {(:id from-bucket) (or (:meta from-bucket) {})})))

(defn combine-meta
  "The poured bucket's meta per pour-in's :meta `strategy`: :snapshot (see
   `snapshot-meta`), or any bucket.core.strategy :meta strategy applied to
   [from-meta to-meta], so :merge lets the to-bucket's keys win."
  [strategy from-bucket to-bucket]
  (if (= :snapshot strategy)
    (snapshot-meta from-bucket to-bucket)
    (strategy/combine-meta strategy [(:meta from-bucket) (:meta to-bucket)])))
