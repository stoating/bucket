(ns bucket.core.options
  "Checking the arguments every bucket operation shares, before it runs:
   one table of option checks (`check-options!`), and checks of buckets and
   steps given as arguments. Mistakes found here throw; a failing step never
   does (see bucket.monad.run)."
  (:require [bucket.types :refer [OptionCheck]]
            [bucket.opts :as opts]
            [bucket.core.type :as type]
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
  {:malli/schema [:=> [:cat :keyword :string :any] :any]}
  [option op pred]
  (when-not (or (fn? pred) (var? pred))
    (let [[item example] (if-options option)]
      (throw (ex-info (str op ": " option " must be a function of " item ", such as " example
                           ", got " (opts/type-name pred))
                      {:option option :value pred}))))
  pred)

(defn check-throw-if!
  "Throw unless :throw-if is a function or a var."
  {:malli/schema [:=> [:cat :string :any] :any]}
  [op pred]
  (check-if! :throw-if op pred))

(defn check-fn-name!
  "Validate a :fn-name option: a non-blank string."
  {:malli/schema [:=> [:cat :string :any] :any]}
  [op v]
  (when-not (and (string? v) (not (clojure.string/blank? v)))
    (throw (ex-info (str op ": :fn-name must be a non-blank string, got " (opts/shown-value v))
                    {:option :fn-name :value (opts/shown-value v)})))
  v)

(defn- check-boolean!
  {:malli/schema [:=> [:cat :keyword] OptionCheck]}
  [k]
  (fn [op v] (opts/check-booleans! op [k] {k v})))

(defn- check-fn-of!
  "The check of option `k`, a function of `what`; nil too when `nil-ok?` (the default)."
  {:malli/schema [:=> [:cat :keyword :string :boolean] OptionCheck]}
  [k what nil-ok?]
  (fn [op f]
    (when-not (and nil-ok? (nil? f))
      (opts/check-fn! op k what f))))

(def ^:private option-checks
  "How each option shared by several operations is checked: (check op value)."
  {:meta-fn (check-fn-of! :meta-fn "the metas" false)
   :logs-fn (check-fn-of! :logs-fn "the log vectors" false)
   :errors-fn (check-fn-of! :errors-fn "the error vectors" false)
   :continue-if (partial check-if! :continue-if)
   :recover-if (partial check-if! :recover-if)
   :grab-if (partial check-if! :grab-if)
   :unwrap-secrets? (check-boolean! :unwrap-secrets?)
   :fail-fast? (check-boolean! :fail-fast?)
   :capture-stdout? (check-boolean! :capture-stdout?)
   :throw-if check-throw-if!
   :fn-name check-fn-name!
   :record-fn (check-fn-of! :record-fn "one entry" true)})

(defn check-options!
  "Throw unless `options` has only `allowed` keys, each valid; `own` checks go over the shared ones."
  {:malli/schema [:function
                 [:=> [:cat :string [:set :keyword] [:maybe :map]] [:maybe :map]]
                 [:=> [:cat :string [:set :keyword] [:maybe :map] [:map-of :keyword OptionCheck]] [:maybe :map]]]}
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
  {:malli/schema [:=> [:cat :string [:sequential :keyword]] :string]}
  [op conflicting]
  (str op ": :fail-fast? true stops at the first failure like the plain monad, "
       "so it can't be combined with " (clojure.string/join ", " conflicting)))

(defn check-fail-fast!
  "Throw when :fail-fast? true comes with any of `vanilla-excludes`, which the plain monad ignores."
  {:malli/schema [:=> [:cat :string :map [:sequential :keyword]] :nil]}
  [op options vanilla-excludes]
  (let [conflicting (->> vanilla-excludes
                         (filter (partial contains? options))
                         sort)]
    (when (and (true? (:fail-fast? options)) (seq conflicting))
      (throw (ex-info (fail-fast-conflict-message op conflicting)
                      {:fn op :options (vec conflicting)})))))

(defn check-combine-opts!
  "Throw unless the options of gather and gather-with are valid; :fail-fast? excludes the strategies."
  {:malli/schema [:=> [:cat :string :map] :map]}
  [op options]
  (check-options! op #{:logs-fn :meta-fn :errors-fn :fail-fast?} options)
  (check-fail-fast! op options [:logs-fn :meta-fn :errors-fn])
  options)

(defn check-buckets!
  "Throw unless every element of `buckets` is a Bucket (the message counts from 1),
   the message ending with `hint` when given."
  {:malli/schema [:function
                 [:=> [:cat :string [:sequential :any]] :nil]
                 [:=> [:cat :string [:sequential :any] [:maybe :string]] :nil]]}
  ([op buckets]
   (check-buckets! op buckets nil))
  ([op buckets hint]
   (doseq [[i b] (map-indexed vector buckets)]
     (when-not (type/bucket? b)
       (throw (ex-info (str op ": argument " (inc i) " is not a bucket (" (opts/type-name b)
                            "); wrap plain values with (bucket/grab x)" (when hint (str ", " hint)))
                       {:index i :arg b}))))))

(defn check-steps!
  "Throw unless every element of `steps` is a function (the message counts from 1)."
  {:malli/schema [:=> [:cat :string [:sequential :any]] :nil]}
  [op steps]
  (doseq [[i f] (map-indexed vector steps)]
    (when-not (ifn? f)
      (throw (ex-info (str op ": step " (inc i) " is not a function (" (opts/type-name f)
                           "); a step takes a value and returns a bucket")
                      {:index i :arg f})))))
