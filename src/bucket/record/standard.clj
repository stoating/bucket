(ns bucket.record.standard
  "Recording functions: what wrap and fill keep of each call. bucket.record
   is the public front door. Whatever one returns is then snapshot
   (bucket.wrap.snapshot), so no recording function can keep a secret."
  (:require [bucket.types :refer [RecordFn RecordStandardOptions keyword-options]]
            [bucket.log.limit :as limit]
            [bucket.opts :as opts]))

(def kinds
  "The kinds of entries a recording function sees."
  [:args :output :return])

(def ^:private kind-switches
  "standard's option turning each kind off."
  {:args :args? :output :output? :return :return?})

(defn- check-standard-opts!
  "Throw unless standard's options are valid."
  {:malli/schema [:=> [:cat :map] :map]}
  [options]
  (opts/check! "record/standard" #{:args? :output? :return? :limits} options)
  (opts/check-booleans! "record/standard" (vals kind-switches) options)
  (limit/check-per-kind! "record/standard" kinds options)
  options)

(defn standard
  "bucket.record/standard: the standard recording function."
  {:malli/schema [:=> [:cat (keyword-options RecordStandardOptions)] RecordFn]}
  [& args]
  (let [options (check-standard-opts! (opts/keyword-args "record/standard" args))
        limits (:limits options)]
    (fn [entry]
      (let [kind (:kind entry)
            kept? (get options (kind-switches kind) true)
            own (limit/for-kind kinds limits kind)]
        (when kept?
          (cond-> entry
            (map? own) (assoc :limits own)))))))

(def default-record-fn
  "What wrap and fill record with when given no recording function."
  (standard))


