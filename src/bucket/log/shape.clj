(ns bucket.log.shape
  "Log functions: what of a bucket's logs is printed, and how. bucket.log is
   the public front door. `standard` turns recorded entries into lines:

   {:kind :enter  :fn \"f\"}                          --> f
   {:kind :args   :fn \"f\" :value [1]}               args: [1]
   {:kind :output :fn \"f\" :value \"hi\"}              hi
   {:kind :return :fn \"f\" :value 2}                 returning: 2
   {:kind :exit   :fn \"f\" :caller \"g\"}             <-- f (g)
   {:kind :skip   :fn \"g\" :value \"skipped pass g...\"} skipped pass g...

   Read next: bucket.log.shape.parts, the parts it is built from."
  (:require [bucket.types :refer [LogFn LogSink LogStandardOptions keyword-options]]
            [bucket.core.type :as type]
            [bucket.log.entry :as entry]
            [bucket.log.limit :as limit]
            [bucket.log.shape.parts :as parts]
            [bucket.util.entries :refer [pipeline]]
            [bucket.util.format :as format]
            [bucket.opts :as opts]))

(defn- per-kind-limits?
  "Are standard's :limits given per kind, as {:args {...} :return {...}}?"
  {:malli/schema [:=> [:cat :any] [:maybe :boolean]]}
  [limits]
  (and (map? limits)
       (seq limits)
       (every? (set parts/limited-kinds) (keys limits))))

(defn- check-standard-opts!
  "Throw unless standard's options are valid."
  {:malli/schema [:=> [:cat :map] :map]}
  [{:keys [limits note-passed? spacing] :as options}]
  (opts/check! "log/standard" #{:limits :note-passed? :spacing} options)
  (when (and (contains? options :spacing) (not (nat-int? spacing)))
    (throw (ex-info (str "log/standard: :spacing must be a non-negative integer (spaces per nesting level), got "
                         (pr-str spacing))
                    {:option :spacing :value spacing})))
  (when (and (contains? options :note-passed?) (not (boolean? note-passed?)))
    (throw (ex-info (str "log/standard: :note-passed? must be true or false, got " (pr-str note-passed?))
                    {:option :note-passed? :value note-passed?})))
  (if (per-kind-limits? limits)
    (doseq [[kind kind-limits] limits]
      (limit/check! "log/standard" kind kind-limits))
    (when (contains? options :limits)
      (limit/check! "log/standard" :limits limits)))
  options)

(defn- limit-parts
  "The `limited` parts for standard's :limits."
  {:malli/schema [:=> [:cat :any] [:vector LogFn]]}
  [limits]
  (if (per-kind-limits? limits)
    (mapv (fn [[kind kind-limits]] (parts/limited kind kind-limits)) limits)
    [(parts/limited limits)]))

(defn standard
  "bucket.log/standard: note-passed, limited, render, indented."
  {:malli/schema [:=> [:cat (keyword-options LogStandardOptions)] LogFn]}
  [& args]
  (let [{:keys [limits note-passed? spacing] :or {note-passed? true spacing format/spacing} :as options}
        (opts/keyword-args "log/standard" args)]
    (check-standard-opts! options)
    (apply pipeline (cond-> []
                      note-passed?                   (conj parts/note-passed)
                      (contains? options :limits)    (into (limit-parts limits))
                      true                           (conj parts/render (parts/indented spacing))))))

(def default-log-fn
  "What spill and bucket.log/print run when given no log function."
  (standard))

(defn check-log-fn!
  "Throw unless `log-fn`, a :log-fn option of `op`, is nil or a function."
  {:malli/schema [:=> [:cat :string :any] :any]}
  [op log-fn]
  (when-not (or (nil? log-fn) (ifn? log-fn))
    (throw (ex-info (str op ": :log-fn must be a function of the log entries, got "
                         (type/type-name log-fn))
                    {:option :log-fn})))
  log-fn)

(defn shown
  "`sink` with its logs as `log-fn` (default `default-log-fn`) shows them."
  {:malli/schema [:=> [:cat [:maybe LogFn] LogSink] LogSink]}
  [log-fn sink]
  (let [show (or log-fn default-log-fn)]
    (->> sink
         entry/logs-of
         vec
         show
         (entry/with-logs sink))))
