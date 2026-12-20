(ns bucket.core.options
  "Checking the arguments every bucket operation shares, before it runs:
   one table of option checks (`check-options!`), and checks of buckets and
   steps given as arguments. Mistakes found here throw; a failing step never
   does (see bucket.monad.run)."
  (:require [bucket.opts :as opts]
            [bucket.core.strategy :as strategy]
            [bucket.core.type :as type]
            [bucket.record.standard :as record]
            [clojure.string]))

(def ^:private if-options
  "What each -if option's predicate is called with, and an example."
  {:throw-if ["the exception" "any? to let every exception through"]
   :grab-if ["an argument" "nil?"]
   :continue-if ["one error entry" "bucket.error/reported?"]
   :recover-if ["one error entry" "bucket.error/reported?"]})

(defn check-if!
  "Throw unless `pred`, given as -if `option`, is a function or a var. A
   keyword is refused: (:fatal? e) on an exception is always nil."
  [option op pred]
  (when-not (or (fn? pred) (var? pred))
    (let [[item example] (if-options option)]
      (throw (ex-info (str op ": " option " must be a function of " item ", such as " example
                           ", got " (type/type-name pred))
                      {:option option :value pred}))))
  pred)

(defn check-throw-if!
  "Throw unless :throw-if is a function or a var."
  [op pred]
  (check-if! :throw-if op pred))

(defn check-booleans!
  "Throw unless each of the options `ks` that is given is true or false."
  [op ks options]
  (doseq [k ks
          :when (and (contains? options k) (not (boolean? (get options k))))]
    (throw (ex-info (str op ": " k " must be true or false, got " (pr-str (get options k)))
                    {:option k :value (get options k)}))))

(defn check-fn-name!
  "Validate a :fn-name option: a non-blank string."
  [op v]
  (when-not (and (string? v) (not (clojure.string/blank? v)))
    (throw (ex-info (str op ": :fn-name must be a non-blank string, got " (pr-str v))
                    {:option :fn-name :value v})))
  v)

(defn- check-boolean! [k]
  (fn [op v] (check-booleans! op [k] {k v})))

(defn- check-choice! [k choices]
  (fn [op v] (opts/check-choice! op k choices v)))

(def ^:private option-checks
  "How each option shared by several operations is checked: (check op value)."
  {:meta-fn (partial strategy/check-fn! :meta-fn)
   :logs-fn (partial strategy/check-fn! :logs-fn)
   :errors-fn (partial strategy/check-fn! :errors-fn)
   :continue-if (partial check-if! :continue-if)
   :recover-if (partial check-if! :recover-if)
   :grab-if (partial check-if! :grab-if)
   :unmark-args (check-choice! :unmark-args [:auto :never])
   :fail-fast? (check-boolean! :fail-fast?)
   :capture-stdout? (check-boolean! :capture-stdout?)
   :throw-if check-throw-if!
   :fn-name check-fn-name!
   :record-fn record/check-record-fn!})

(defn check-options!
  "Throw unless `options` has only `allowed` keys, each valid; `own` checks go over the shared ones."
  ([op allowed options]
   (check-options! op allowed options {}))
  ([op allowed options own]
   (opts/check! op allowed options)
   (doseq [[k v] (sort-by key options)
           :let [check (get own k (get option-checks k))]
           :when check]
     (check op v))
   options))

(defn- fail-fast-conflict-message
  "Why :fail-fast? can't be combined with the options `conflicting`."
  [op conflicting]
  (str op ": :fail-fast? true stops at the first failure like the plain monad, "
       "so it can't be combined with " (clojure.string/join ", " conflicting)))

(defn check-fail-fast!
  "Throw when :fail-fast? true comes with any of `vanilla-excludes`, which the plain monad ignores."
  [op options vanilla-excludes]
  (let [conflicting (->> vanilla-excludes
                         (filter (partial contains? options))
                         sort)]
    (when (and (true? (:fail-fast? options)) (seq conflicting))
      (throw (ex-info (fail-fast-conflict-message op conflicting)
                      {:fn op :options (vec conflicting)})))))

(defn check-combine-opts!
  "Throw unless the options of gather and gather-with are valid; :fail-fast? excludes the strategies."
  [op options]
  (check-options! op #{:logs-fn :meta-fn :errors-fn :fail-fast?} options)
  (check-fail-fast! op options [:logs-fn :meta-fn :errors-fn])
  options)

(defn check-buckets!
  "Throw unless every element of `buckets` is a Bucket (the message counts from 1),
   the message ending with `hint` when given."
  ([op buckets]
   (check-buckets! op buckets nil))
  ([op buckets hint]
   (doseq [[i b] (map-indexed vector buckets)]
     (when-not (type/bucket? b)
       (throw (ex-info (str op ": argument " (inc i) " is not a bucket (" (type/type-name b)
                            "); wrap plain values with (bucket/grab x)" (when hint (str ", " hint)))
                       {:index i :arg b}))))))

(defn check-steps!
  "Throw unless every element of `steps` is a function (the message counts from 1)."
  [op steps]
  (doseq [[i f] (map-indexed vector steps)]
    (when-not (ifn? f)
      (throw (ex-info (str op ": step " (inc i) " is not a function (" (type/type-name f)
                           "); a step takes a value and returns a bucket")
                      {:index i :arg f})))))
