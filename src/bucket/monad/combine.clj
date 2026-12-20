(ns bucket.monad.combine
  "Many buckets into one: what gather, gather-with and lift do that the
   plain monad doesn't. Every input is looked at, its entries tagged with
   the id of the bucket they came from and combined per the strategies
   (bucket.core.strategy). Lift then calls a plain function on the values
   (`invoke`). Used by bucket.monad; one step on one bucket is in
   bucket.monad.run."
  (:require [bucket.core.options :as options]
            [bucket.core.strategy :as strategy]
            [bucket.core.type :as type]
            [bucket.log.entry :as log-entry]
            [bucket.monad.run :as run]
            [clj-ulid :as ulid]))

(defn- tagged-entries
  "The `k` entries (:logs or :errors) of `bucket`, each tagged with its id."
  [k bucket]
  (type/tag (get bucket k) (:id bucket)))

(defn combine
  "A new Bucket holding the values of `buckets`, their entries tagged with
   their bucket's id and combined per the strategies in `options`."
  [op buckets {:keys [logs meta errors]
               :or {logs :concat meta :merge errors :collect}
               :as options}]
  (options/check-combine-opts! op options)
  (let [bs (vec buckets)]
    (options/check-buckets! op bs)
    {:id (ulid/ulid)
     :meta (strategy/combine-meta meta (map :meta bs))
     :value (mapv :value bs)
     :logs (->> bs
                (map (partial tagged-entries :logs))
                (strategy/combine-logs logs))
     :errors (->> bs
                  (map (partial tagged-entries :errors))
                  (strategy/combine-errors errors))}))

(defn grab-args
  "Call arguments as Buckets per `mode`: :auto (grab non-buckets), :never, :always."
  [op mode args]
  (case mode
    :auto (mapv (fn [arg] (if (type/bucket? arg) arg (type/make op {:value arg}))) args)
    :never (vec args)
    :always (mapv (fn [arg] (type/make op {:value arg})) args)))

(defn combine-args
  "`combine`, continuing the first bucket (its :id and :name); a nil
   :value when any argument failed, since the call won't happen."
  [op buckets options]
  (options/check-buckets! op buckets)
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
  [f call meta-strategy]
  (let [ret (apply f (:value call))]
    (if (type/bucket? ret)
      (run/continue-with call ret meta-strategy)
      (assoc call :value ret))))

(defn invoke
  "Apply plain `f` to the values of call bucket `call` (from `combine-args`);
   exceptions become errors per :catch? (see bucket.core.type/attempt-fn)."
  [f call {:keys [meta catch? op] :or {meta :merge catch? true op "bucketize"}}]
  (binding [log-entry/*depth* (log-entry/next-depth (:logs call))]
    (if (type/failed? call)
      (run/skip call op f true)
      (let [[ret failure] ((type/attempt-fn catch?) (fn [] (apply-to-values f call meta)))]
        (if failure
          (type/fail-caught call failure)
          ret)))))
