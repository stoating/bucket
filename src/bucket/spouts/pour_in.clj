(ns bucket.spouts.pour-in
  "The bucket pour-in returns: its options, the to-bucket's identity, both
   buckets' meta, logs and errors combined (bucket.core.strategy), and
   the values combined (bucket.spouts.pour). Used by bucket.spouts/pour-in."
  (:require [bucket.types :refer [Bucket ErrorsFn LogsFn MetaFn PourType]]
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
                               :snapshot? (fn [op v] (options/check-booleans! op [:snapshot?] {:snapshot? v}))})
      check-snapshot-alone!))

(defn with-meta-fn
  "`given` with :snapshot? true turned into the :meta-fn it stands for (bucket.spouts.pour/snapshot)."
  {:malli/schema [:=> [:cat :map Bucket] :map]}
  [given from-bucket]
  (cond-> given
    (:snapshot? given) (assoc :meta-fn (pour/snapshot from-bucket))))

(defn- entries-into
  "`bucket`'s `k` entries as they go into the poured result: tagged when it
   is another bucket, so strategies see them as they end up."
  {:malli/schema [:=> [:cat Bucket [:enum :logs :errors] Bucket] [:vector :map]]}
  [to-bucket k bucket]
  (if (= (:id bucket) (:id to-bucket))
    (vec (get bucket k))
    (type/tag (get bucket k) (:id bucket))))

(defn poured
  "The result of pouring, its value nil: to-bucket's identity, both buckets' meta, logs and errors combined."
  {:malli/schema [:=> [:cat Bucket Bucket [:map
                                         [:name {:optional true} [:maybe :string]]
                                         [:meta-fn MetaFn]
                                         [:logs-fn LogsFn]
                                         [:errors-fn ErrorsFn]]]
                  Bucket]}
  [to-bucket from-bucket {:keys [name meta-fn logs-fn errors-fn]}]
  (let [entries (fn [k] (mapv (partial entries-into to-bucket k) [from-bucket to-bucket]))
        result-name (or name (:name to-bucket))]
    (cond-> {:id (:id to-bucket)
             :meta (strategy/combine-meta meta-fn [(:meta from-bucket) (:meta to-bucket)])
             :value nil
             :logs (->> (entries :logs)
                        (strategy/combine-logs logs-fn)
                        vec)
             :errors (strategy/combine-errors errors-fn (entries :errors))}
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
