(ns monad
  "The monad operations of the Bucket type: pure, bind, fmap, join, lift, >>,
   sequence-m, map-m and recover (MonadError's catchError).

   The Bucket type itself and the machinery these build on (failure handling,
   origin tagging, combining strategies) live in bucket.core."
  (:require [bucket.core :as core]
            [schemas.bucket :as bs]))

(defn pure
  "Wrap a value in a Bucket (return).

   Forms:
   - (pure)                          empty bucket, nil value
   - (pure value)
   - (pure value :opt v ...)         odd arg count: first arg is the value
   - (pure :value v :opt v ...)      even arg count: all keyword options

   Options: :value, :logs, :errors, :meta, :name (see bucket.core/make).
   Unknown options throw.

   Schema:
   ```clojure
   [:=> [:cat [:* [:cat :keyword :any]]] Bucket]
   ```"
  {:malli/schema [:=> [:cat [:* [:cat :keyword :any]]] bs/Bucket]}
  ([]
   (pure :value nil))
  ([value]
   (pure :value value))
  ([a b & rest]
   (core/make "grab" (if (odd? (+ 2 (count rest)))
                       (apply hash-map :value a b rest)
                       (apply hash-map a b rest)))))

(defn bind
  "Chain Bucket computations (bind).

   A failed bucket is returned unchanged. Otherwise (f value) must return a
   Bucket, whose value and errors are taken and whose logs are appended; the
   result keeps `bucket`'s :id and :name. Exceptions thrown by f, or f
   returning a non-bucket, fail the result.

   Options:
   - :meta        combine the bucket's meta with the step's (default :merge);
                  see bucket.strategy
   - :on-failure  what to do when `bucket` already failed:
                  :skip (default) return it without calling f
                  :continue run f on the current value anyway; the existing
                    errors are kept and f's errors are added
                  [:continue-if pred] continue when (pred errors) is truthy,
                    else skip
   - :log-skip?   log a :warning when the step is skipped (default
                  bucket.core/*log-skips?*, true)

   Schema:
   ```clojure
   [:=> [:cat Bucket ifn?] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket ifn?] bs/Bucket]}
  ([bucket f]
   (bind bucket f {}))
  ([bucket f {:keys [meta on-failure log-skip?]
              :or {meta :merge on-failure :skip}
              :as options}]
   (core/check-step-opts! "pass" #{:meta :on-failure :log-skip?} options)
   (if (core/proceed? bucket on-failure)
     (core/absorb bucket (core/call-step "pass" f (:value bucket)) meta)
     (core/skip bucket "pass" f (if (some? log-skip?) log-skip? core/*log-skips?*)))))

(defn fmap
  "Apply a plain function to the value inside a Bucket (fmap).

   A failed bucket skips f (logged per bucket.core/*log-skips?*). An exception
   thrown by f fails the bucket instead of escaping.

   Schema:
   ```clojure
   [:=> [:cat ifn? Bucket] Bucket]
   ```"
  {:malli/schema [:=> [:cat ifn? bs/Bucket] bs/Bucket]}
  [f bucket]
  (if (core/failed? bucket)
    (core/skip bucket "stir-in" f core/*log-skips?*)
    (core/try-catching #(core/fail bucket %)
      (update bucket :value f))))

(defn join
  "Flatten a Bucket whose value is a Bucket (join).

   The inner bucket's value and errors are taken and its logs appended; the
   outer :id and :name are kept. A value that is not a Bucket is a type error
   and fails the result.

   Options:
   - :meta  combine outer and inner meta (default :merge)

   Schema:
   ```clojure
   [:=> [:cat Bucket] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket] bs/Bucket]}
  ([bucket]
   (join bucket {}))
  ([bucket {:keys [meta] :or {meta :merge} :as options}]
   (core/check-meta-opts! "consolidate" options)
   (cond
     (core/failed? bucket) bucket
     (core/bucket? (:value bucket)) (core/absorb bucket (:value bucket) meta)
     :else (core/fail bucket {:message (str "consolidate: the value must be a bucket, but it is "
                                            (core/type-name (:value bucket)))}))))

(defn lift
  "Lift a plain function of any number of arguments to work on Buckets.

   ((lift f) b1 b2 ...) calls (f v1 v2 ...) and returns a Bucket that continues
   b1 (same :id and :name). Errors in any argument short-circuit; exceptions
   thrown by f become :errors. f may also return a Bucket, which is absorbed.

   Options:
   - :meta        combine the arguments' meta and a returned bucket's (default :merge)
   - :log-skip?   log a :warning when f is skipped (default bucket.core/*log-skips?*)
   - :grab-args   :never (default) arguments must be buckets | :auto grab
                  each argument that isn't a bucket | :always grab every one

   Schema:
   ```clojure
   [:=> [:cat ifn?] ifn?]
   ```"
  {:malli/schema [:=> [:cat ifn?] ifn?]}
  ([f]
   (lift f {}))
  ([f {:keys [meta log-skip? grab-args] :or {meta :merge grab-args :never} :as options}]
   (core/check-step-opts! "bucketize" #{:meta :log-skip? :grab-args} options)
   (fn [& args]
     (core/invoke f (core/combine-args "bucketize"
                                       (core/grab-args "bucketize" grab-args args)
                                       {:meta meta})
                  {:meta meta :op "bucketize" :log-skip? log-skip?}))))

(defn recover
  "Handle a failed Bucket (MonadError's catchError).

   If `bucket` has no errors it is returned unchanged and f is not called.
   Otherwise (f errors) is called with the errors vector and must return a
   Bucket, which replaces the failure: its value and errors are taken (so a
   successful bucket clears the errors, a failed one replaces them) and its
   logs appended. The result keeps `bucket`'s :id and :name, and an :info log
   entry records which errors were recovered from.

   If f throws or returns a non-bucket, the original errors are kept and the
   new error is added.

   Options:
   - :meta  combine the bucket's meta with the returned bucket's (default :merge)

   Schema:
   ```clojure
   [:=> [:cat Bucket ifn?] Bucket]
   ```"
  {:malli/schema [:=> [:cat bs/Bucket ifn?] bs/Bucket]}
  ([bucket f]
   (recover bucket f {}))
  ([bucket f {:keys [meta] :or {meta :merge} :as options}]
   (core/check-meta-opts! "recover" options)
   (if-not (core/failed? bucket)
     bucket
     (let [errors (:errors bucket)
           ret (core/try-catching (fn [t] {::thrown t}) (f errors))]
       (cond
         (and (map? ret) (contains? ret ::thrown))
         (core/fail bucket (::thrown ret))

         (not (core/bucket? ret))
         (core/fail bucket {:message (str "recover: the handler must return a bucket (use grab), but it returned "
                                          (core/type-name ret))})

         :else
         (core/absorb (cond-> (assoc bucket :errors [])
                        (not (core/failed? ret)) (core/log-recovered errors))
                      ret meta))))))

(defn >>
  "Left-to-right Kleisli composition: ((>> f g) x) = (bind (f x) g).

   Schema:
   ```clojure
   [:=> [:cat ifn? ifn?] ifn?]
   ```"
  {:malli/schema [:=> [:cat ifn? ifn?] ifn?]}
  [f g]
  (fn [x] (bind (core/call-step "pass->" f x) g)))

(defn sequence-m
  "Collect buckets into one new Bucket whose :value is the vector of values.

   Every bucket is looked at: by default all errors are collected, so the
   result fails if any input failed. Log and error entries are tagged with
   :bucket, the id of the input they came from. The result is a new bucket
   (fresh :id, no :name).

   Options (see bucket.strategy):
   - :logs    :concat (default) | :chronological | :take-first | :take-last | :drop | [:keep-if pred] | fn
   - :meta    :merge (default) | :take-first | :take-last | [:take-if pred] | fn
   - :errors  :collect (default) | :take-first | fn

   Schema:
   ```clojure
   [:=> [:cat [:sequential Bucket]] Bucket]
   ```"
  {:malli/schema [:=> [:cat [:sequential bs/Bucket]] bs/Bucket]}
  ([buckets]
   (sequence-m buckets {}))
  ([buckets options]
   (core/collect "gather" buckets options)))

(defn map-m
  "Call f (value -> Bucket) on each item and gather the results.

   Each call is protected like a `bind` step: exceptions and non-bucket returns
   become errors of that item. Takes the same options as `sequence-m`.

   Schema:
   ```clojure
   [:=> [:cat ifn? sequential?] Bucket]
   ```"
  {:malli/schema [:=> [:cat ifn? sequential?] bs/Bucket]}
  ([f xs]
   (map-m f xs {}))
  ([f xs options]
   (core/check-collect-opts! "gather-with" options)
   (core/collect "gather-with" (mapv #(core/call-step "gather-with" f %) xs) options)))
