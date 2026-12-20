(ns bucket.spouts.pour-in
  "The bucket pour-in returns: its options, the to-bucket's identity, both
   buckets' meta, logs and errors combined (bucket.core.strategy), and
   the values combined (bucket.spouts.pour). Used by bucket.spouts/pour-in."
  (:require [bucket.types :refer [Bucket PourType Strategies]]
            [bucket.opts :as opts]
            [bucket.core.options :as options]
            [bucket.core.strategy :as strategy]
            [bucket.core.type :as type]
            [bucket.spouts.pour :as pour]))

(def defaults
  "pour-in's options when not given."
  (merge strategy/defaults {:type :auto :snapshot? false}))

(defn- check-snapshot-alone!
  {:malli/schema [:=> [:cat :map] :map]}
 
  [given]
  (when (and (true? (:snapshot? given)) (contains? given :meta-fn))
    (throw (ex-info "pour-in: :snapshot? true keeps to's meta and from's apart, so it can't be combined with :meta-fn"
                    {:fn "pour-in" :options [:meta-fn :snapshot?]})))
  given)

(defn check-pour-in-opts!
  "Throw unless pour-in's options are valid."
  {:malli/schema [:=> [:cat [:maybe :map]] [:maybe :map]]}
  [given]
  (-> (options/check-options! "pour-in" #{:name :meta-fn :snapshot? :type :logs-fn :errors-fn} given
                              {:type (fn [op t] (opts/check-choice! op :type pour/pour-types t fn? "a function"))
                               :snapshot? (fn [op v] (opts/check-booleans! op [:snapshot?] {:snapshot? v}))})
      check-snapshot-alone!))

(defn with-meta-fn
  "`given` with :snapshot? true turned into the :meta-fn it stands for (bucket.spouts.pour/snapshot)."
  {:malli/schema [:=> [:cat :map Bucket] :map]}
  [given from-bucket]
  (cond-> given
    (:snapshot? given) (assoc :meta-fn (pour/snapshot from-bucket))))

(defn poured
  "The result of pouring, its value nil: to-bucket's identity, both buckets' meta, logs and errors combined."
  {:malli/schema [:=> [:cat Bucket Bucket [:and Strategies [:map [:name {:optional true} [:maybe :string]]]]]
                  Bucket]}
  [to-bucket from-bucket {:keys [name] :as options}]
  (let [result-name (or name (:name to-bucket))
        {:keys [meta logs errors]} (strategy/combine-buckets options (:id to-bucket) [from-bucket to-bucket])]
    (cond-> {:id (:id to-bucket) :meta meta :value nil :logs logs :errors errors}
      result-name (assoc :name result-name))))

(defn with-poured-value
  "`result` holding the poured values combined per `pour-type`, unless it failed; a throw fails it."
  {:malli/schema [:=> [:cat Bucket PourType Bucket Bucket] Bucket]}
  [result pour-type from-bucket to-bucket]
  (if (type/failed? result)
    result
    (let [[value failure] (type/attempt (fn [] (pour/combine pour-type (:value from-bucket) (:value to-bucket))))]
      (if failure
        (type/fail-caught result failure)
        (assoc result :value value)))))
