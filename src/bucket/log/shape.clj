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
            [bucket.log.entry :as entry]
            [bucket.log.limit :as limit]
            [bucket.log.shape.parts :as parts]
            [bucket.util.entries :as entries :refer [pipeline]]
            [bucket.util.format :as format]
            [bucket.opts :as opts]))

(defn- check-standard-opts!
  "Throw unless standard's options are valid."
  {:malli/schema [:=> [:cat :map] :map]}
  [options]
  (opts/check! "log/standard" #{:limits :note-passed? :spacing :enter-fn :exit-fn} options)
  (doseq [option [:enter-fn :exit-fn]]
    (when (contains? options option)
      (opts/check-fn! "log/standard" option "a traced call's log entry" (get options option))))
  (when (contains? options :spacing)
    (parts/check-spacing! "log/standard" (:spacing options)))
  (opts/check-booleans! "log/standard" [:note-passed?] options)
  (limit/check-per-kind! "log/standard" parts/limited-kinds options)
  options)

(defn- limit-parts
  "The `limited` parts for standard's :limits."
  {:malli/schema [:=> [:cat :any] [:vector LogFn]]}
  [limits]
  (if (limit/per-kind? parts/limited-kinds limits)
    (mapv (fn [[kind kind-limits]] (parts/limited kind kind-limits)) limits)
    [(parts/limited limits)]))

(defn standard
  "bucket.log/standard: note-passed, limited, rendered (with :enter-fn, :exit-fn), indented."
  {:malli/schema [:=> [:cat (keyword-options LogStandardOptions)] LogFn]}
  [& args]
  (let [{:keys [limits note-passed? spacing] :or {note-passed? true spacing format/spacing} :as options}
        (opts/keyword-args "log/standard" args)]
    (check-standard-opts! options)
    (apply pipeline (cond-> []
                      note-passed?                   (conj parts/note-passed)
                      (contains? options :limits)    (into (limit-parts limits))
                      true                           (conj (parts/rendered (select-keys options [:enter-fn :exit-fn]))
                                                           (parts/indented spacing))))))

(def default-log-fn
  "What spill and bucket.log/print run when given no log function."
  (standard))

(defn shown
  "`sink` with its logs as `log-fn` (default `default-log-fn`) shows them."
  {:malli/schema [:=> [:cat [:maybe LogFn] LogSink] LogSink]}
  [log-fn sink]
  (let [show (or log-fn default-log-fn)]
    (->> sink
         entry/logs-of
         vec
         show
         (entries/with :logs sink))))
