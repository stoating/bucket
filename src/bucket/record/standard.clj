(ns bucket.record.standard
  "Recording functions: what wrap and fill keep of each call. bucket.record
   is the public front door. Whatever one returns is then snapshot
   (bucket.wrap.snapshot), so no recording function can keep a secret."
  (:require [bucket.types :refer [RecordFn RecordStandardOptions keyword-options]]
            [bucket.core.type :as type]
            [bucket.log.limit :as limit]
            [bucket.opts :as opts]))

(def kinds
  "The kinds of entries a recording function sees."
  [:args :output :return])

(def ^:private kind-switches
  "standard's option turning each kind off."
  {:args :args? :output :output? :return :return?})

(defn- per-kind-limits?
  "Are standard's :limits given per kind, as {:args {...} :return {...}}?"
  {:malli/schema [:=> [:cat :any] [:maybe :boolean]]}
  [limits]
  (and (map? limits)
       (seq limits)
       (every? (set kinds) (keys limits))))

(defn- check-standard-opts!
  "Throw unless standard's options are valid."
  {:malli/schema [:=> [:cat :map] :map]}
  [{:keys [limits] :as options}]
  (opts/check! "record/standard" #{:args? :output? :return? :limits} options)
  (doseq [switch (vals kind-switches)]
    (when (and (contains? options switch) (not (boolean? (get options switch))))
      (throw (ex-info (str "record/standard: " switch " must be true or false, got " (pr-str (get options switch)))
                      {:option switch :value (get options switch)}))))
  (if (per-kind-limits? limits)
    (doseq [[kind kind-limits] limits]
      (limit/check! "record/standard" kind kind-limits))
    (when (contains? options :limits)
      (limit/check! "record/standard" :limits limits)))
  options)

(defn- kind-limits
  "The limits standard's `limits` set for entries of `kind`, or nil."
  {:malli/schema [:=> [:cat :any [:enum :args :output :return]] :any]}
  [limits kind]
  (if (per-kind-limits? limits)
    (get limits kind)
    limits))

(defn standard
  "bucket.record/standard: the standard recording function."
  {:malli/schema [:=> [:cat (keyword-options RecordStandardOptions)] RecordFn]}
  [& args]
  (let [options (check-standard-opts! (opts/keyword-args "record/standard" args))
        limits (:limits options)]
    (fn [entry]
      (let [kind (:kind entry)
            kept? (get options (kind-switches kind) true)
            own (kind-limits limits kind)]
        (when kept?
          (cond-> entry
            (map? own) (assoc :limits own)))))))

(def default-record-fn
  "What wrap and fill record with when given no recording function."
  (standard))

(defn check-record-fn!
  "Throw unless :record-fn is nil or a function."
  {:malli/schema [:=> [:cat :string :any] :any]}
  [op record-fn]
  (when-not (or (nil? record-fn) (ifn? record-fn))
    (throw (ex-info (str op ": :record-fn must be a function of one entry, got "
                         (type/type-name record-fn))
                    {:option :record-fn})))
  record-fn)
