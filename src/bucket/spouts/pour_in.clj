(ns bucket.spouts.pour-in
  "The bucket pour-in returns: its options, the to-bucket's identity, both
   buckets' meta, logs and errors combined (bucket.core.strategy), and
   the values combined (bucket.spouts.pour). Used by bucket.spouts/pour-in."
  (:require [bucket.opts :as opts]
            [bucket.core.options :as options]
            [bucket.core.strategy :as strategy]
            [bucket.core.type :as type]
            [bucket.spouts.pour :as pour]))

(def defaults
  "pour-in's options when not given."
  {:type :auto
   :meta :merge
   :logs :concat
   :errors :collect})

(defn check-pour-in-opts!
  "Throw unless pour-in's options are valid."
  [given]
  (options/check-options! "pour-in" #{:name :meta :type :logs :errors} given
                          {:type (fn [op t] (opts/check-choice! op :type pour/pour-types t fn? "a function"))
                           :meta (fn [op meta] (strategy/check-meta! op meta [:snapshot]))}))

(defn- entries-into
  "`bucket`'s `k` entries as they go into the poured result: tagged when it
   is another bucket, so strategies see them as they end up."
  [to-bucket k bucket]
  (if (= (:id bucket) (:id to-bucket))
    (vec (get bucket k))
    (type/tag (get bucket k) (:id bucket))))

(defn poured
  "The result of pouring, its value nil: to-bucket's identity, both buckets' meta, logs and errors combined."
  [to-bucket from-bucket {:keys [name meta logs errors]}]
  (let [entries (fn [k] (mapv (partial entries-into to-bucket k) [from-bucket to-bucket]))
        result-name (or name (:name to-bucket))]
    (cond-> {:id (:id to-bucket)
             :meta (pour/combine-meta meta from-bucket to-bucket)
             :value nil
             :logs (->> (entries :logs)
                        (strategy/combine-logs logs)
                        vec)
             :errors (strategy/combine-errors errors (entries :errors))}
      result-name (assoc :name result-name))))

(defn with-poured-value
  "`result` holding the poured values combined per `pour-type`, unless it failed; a throw fails it."
  [result pour-type from-bucket to-bucket]
  (if (type/failed? result)
    result
    (let [[value failure] (type/attempt (fn [] (pour/combine pour-type (:value from-bucket) (:value to-bucket))))]
      (if failure
        (type/fail-caught result failure)
        (assoc result :value value)))))
