(ns bucket.monad.combine
  "Many buckets into one: what gather, gather-with and lift do that the
   plain monad doesn't. Every input is looked at, its entries tagged with
   the id of the bucket they came from and combined per the strategies
   (bucket.core.strategy). Lift then calls a plain function on the values
   (`invoke`). Used by bucket.monad; one step on one bucket is in
   bucket.monad.run."
  (:require [bucket.types :refer [AnyFn Bucket GatherOptions GrabIf MetaFn ThrowIf]]
            [bucket.core.options :as options]
            [bucket.core.strategy :as strategy]
            [bucket.core.type :as type]
            [bucket.log.entry :as log-entry]
            [bucket.monad.run :as run]
            [clj-ulid :as ulid]))

(defn- tagged-entries
  "The `k` entries (:logs or :errors) of `bucket`, each tagged with its id."
  {:malli/schema [:=> [:cat [:enum :logs :errors] Bucket] [:vector :map]]}
  [k bucket]
  (type/tag (get bucket k) (:id bucket)))

(defn combine
  "A new Bucket holding the values of `buckets`, their entries tagged with
   their bucket's id and combined per the strategies in `options`."
  {:malli/schema [:=> [:cat :string [:sequential Bucket] [:maybe GatherOptions]] Bucket]}
  [op buckets {:keys [logs-fn meta-fn errors-fn]
               :or {logs-fn (:logs-fn strategy/defaults)
                    meta-fn (:meta-fn strategy/defaults)
                    errors-fn (:errors-fn strategy/defaults)}
               :as options}]
  (options/check-combine-opts! op options)
  (let [bs (vec buckets)]
    (options/check-buckets! op bs)
    {:id (ulid/ulid)
     :meta (strategy/combine-meta meta-fn (map :meta bs))
     :value (mapv :value bs)
     :logs (->> bs
                (map (partial tagged-entries :logs))
                (strategy/combine-logs logs-fn))
     :errors (->> bs
                  (map (partial tagged-entries :errors))
                  (strategy/combine-errors errors-fn))}))

(defn grab-args
  "Call arguments with each one `grab-if` accepts grabbed into a new Bucket; the rest as given."
  {:malli/schema [:=> [:cat :string GrabIf [:maybe [:sequential :any]]] [:vector :any]]}
  [op grab-if args]
  (mapv (fn [arg] (if (grab-if arg) (type/make op {:value arg}) arg)) args))

(defn combine-args
  "`combine`, continuing the first bucket (its :id and :name); a nil
   :value when any argument failed, since the call won't happen."
  {:malli/schema [:=> [:cat :string [:sequential :any] [:map [:meta-fn {:optional true} MetaFn]]] Bucket]}
  [op buckets options]
  (options/check-buckets! op buckets "or pass a :grab-if that accepts them")
  (if (empty? buckets)
    (type/make op {:value []})
    (let [b0 (first buckets)
          g (combine op buckets options)]
      (-> g
          (assoc :id (:id b0))
          (cond->
            (contains? b0 :name) (assoc :name (:name b0))
            (type/failed? g) (assoc :value nil))
          type/untag-own))))

(defn- apply-to-values
  "Call plain `f` on `call`'s values: a Bucket it returns is continued with, else its value is."
  {:malli/schema [:=> [:cat AnyFn Bucket MetaFn] Bucket]}
  [f call meta-fn]
  (let [ret (apply f (:value call))]
    (if (type/bucket? ret)
      (run/continue-with call ret meta-fn)
      (assoc call :value ret))))

(defn invoke
  "Apply plain `f` to the values of call bucket `call` (from `combine-args`);
   exceptions become errors per :catch? (see bucket.core.type/attempt-fn)."
  {:malli/schema [:=> [:cat AnyFn Bucket [:map
                                    [:meta-fn {:optional true} MetaFn]
                                    [:catch? {:optional true} [:or :boolean ThrowIf]]
                                    [:op {:optional true} :string]]]
                  Bucket]}
  [f call {:keys [meta-fn catch? op] :or {meta-fn merge catch? true op "bucketize"}}]
  (binding [log-entry/*depth* (log-entry/next-depth (:logs call))]
    (if (type/failed? call)
      (run/skip call op f true)
      (let [[ret failure] ((type/attempt-fn catch?) (fn [] (apply-to-values f call meta-fn)))]
        (if failure
          (type/fail-caught call failure)
          ret)))))
