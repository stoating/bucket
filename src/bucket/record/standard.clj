(ns bucket.record.standard
  "Recording functions: what wrap and fill keep of each call. bucket.record is
   the public front door.

   A recording function takes one raw entry of a call, its value as it is,

   {:kind :args   :fn \"f\" :depth 1 :value [1 2]}       the arguments
   {:kind :output :fn \"f\" :depth 1 :value \"a line\"}    a printed line
   {:kind :return :fn \"f\" :depth 1 :value 3}           the returned value
                                                       (its :bucket/show-return view)

   and returns the entry to record (its :value changed or not, and :limits
   for how much of the value to keep), or nil to leave it out. The --> and
   <-- entries are always recorded, without one. Whatever it returns is
   then copied and redacted by bucket (bucket.wrap.recorder/snapshot), so
   no recording function can keep a secret."
  (:require [bucket.core.type :as type]
            [bucket.log.limit :as limit]
            [util.opts :as opts]))

(def kinds
  "The kinds of entries a recording function sees."
  [:args :output :return])

(def ^:private kind-switches
  "standard's option turning each kind off."
  {:args :args? :output :output? :return :return?})

(defn- per-kind-limits?
  "Are standard's :limits given per kind, as {:args {...} :return {...}}?"
  [limits]
  (and (map? limits)
       (seq limits)
       (every? (set kinds) (keys limits))))

(defn- check-standard-opts!
  "Validate standard's options: known keys, booleans for the kinds, and
   :limits as limits or limits per kind. Returns `options`."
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
  [limits kind]
  (if (per-kind-limits? limits)
    (get limits kind)
    limits))

(defn standard
  "The standard recording function: every argument list, printed line and
   returned value, whole.

   Options:
   - :args?, :output?, :return?  record that kind of entry (default true)
   - :limits  how much of each value to keep (bucket.log.limit): a map of
              some of :max-items, :max-depth, :max-string (none by
              default) and :realize (default *limits*', :never), for every
              kind or per kind, {:args {...} :return {...}}; false keeps
              them whole"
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
  "Throw unless `record-fn`, a :record-fn option of `op`, is nil or a
   function."
  [op record-fn]
  (when-not (or (nil? record-fn) (ifn? record-fn))
    (throw (ex-info (str op ": :record-fn must be a function of one entry, got "
                         (type/type-name record-fn))
                    {:option :record-fn})))
  record-fn)
