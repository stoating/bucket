(ns bucket.core.strategy
  "How the :meta, :logs and :errors of several buckets are combined: by a
   function the caller gives, called with the buckets' metas (log vectors,
   error vectors) in order, returning the combined one (nil gives an empty
   one). Log and error entries arrive tagged with their bucket's :bucket.
   - :meta-fn    default clojure.core/merge: later metas win on conflicting
                 keys; (fn [m & _] m) keeps the first
   - :logs-fn    default bucket.log/combine: every bucket's logs in order,
                 shared history once; bucket.log/chronological sorts them by
                 :time; (constantly []) drops them
   - :errors-fn  default clojure.core/concat: every bucket's errors;
                 (fn [& es] (first (filter seq es))) keeps the first failing
                 bucket's"
  (:require [bucket.types :refer [ErrorEntry Errors ErrorsFn LogEntry Logs LogsFn Meta MetaFn]]
            [bucket.log.combine :as log-combine]))

(def defaults
  "The combining functions used when none is given."
  {:meta-fn merge
   :logs-fn log-combine/combine
   :errors-fn concat})

(def ^:private what-each-gets
  {:meta-fn "the metas"
   :logs-fn "the log vectors"
   :errors-fn "the error vectors"})

(defn check-fn!
  "Throw unless `f`, given as `option` (:meta-fn, :logs-fn, :errors-fn), is a function."
  {:malli/schema [:=> [:cat :keyword :string :any] :any]}
  [option fn-name f]
  (when-not (or (fn? f) (var? f))
    (throw (ex-info (str fn-name ": " option " must be a function of " (what-each-gets option) ", got " (pr-str f))
                    {:option option :value f})))
  f)

(defn combine-meta
  "`metas` combined by `meta-fn`, called with them in order; always a map."
  {:malli/schema [:=> [:cat MetaFn [:sequential [:maybe Meta]]] Meta]}
  [meta-fn metas]
  (or (apply meta-fn metas) {}))

(defn combine-logs
  "`log-vecs` combined by `logs-fn`, called with them in order; always a vector."
  {:malli/schema [:=> [:cat LogsFn [:sequential [:sequential LogEntry]]] Logs]}
  [logs-fn log-vecs]
  (vec (apply logs-fn log-vecs)))

(defn combine-errors
  "`error-vecs` combined by `errors-fn`, called with them in order; always a vector."
  {:malli/schema [:=> [:cat ErrorsFn [:sequential [:sequential ErrorEntry]]] Errors]}
  [errors-fn error-vecs]
  (vec (apply errors-fn error-vecs)))
