(ns bucket.wrap.arguments
  "Reading and checking the arguments of bucket.wrap's functions before
   they run: the options of step, trace and wrap, wrap's and fill's
   leading options map, wrap-ns's namespace, with-tracing's thunk.
   Mistakes found here throw."
  (:require [bucket.types :refer [Var]]
            [bucket.opts :as opts]
            [bucket.core.options :as options]
            [bucket.core.type :as type]))

(def step-keys
  "The options of step."
  #{:capture-stdout? :throw-if :record-fn :fn-name :unwrap-secrets?})

(def trace-keys
  "The options of trace."
  #{:record-fn :fn-name :throw-if})

(def ^:private wrap-keys
  #{:throw-if :capture-stdout? :meta-fn :grab-if :unwrap-secrets? :fn-name :record-fn})

(defn check-wrap-opts!
  "Throw unless wrap's (and wrap-ns's) options are valid."
  {:malli/schema [:=> [:cat [:maybe :map]] [:maybe :map]]}
  [opts]
  (options/check-options! "wrap" wrap-keys opts))

(defn- options-map?
  "Is `x` wrap's leading options map (a map that isn't a bucket)?"
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (and (map? x) (not (type/bucket? x))))

(defn split-options
  "wrap's arguments as [options f & args], with {} when no options were given."
  {:malli/schema [:=> [:cat [:maybe [:sequential :any]]] [:sequential :any]]}
  [args]
  (if (options-map? (first args))
    args
    (cons {} args)))

(defn check-wrappable!
  "Throw unless wrap was given a function to call."
  {:malli/schema [:=> [:cat :map :any] :nil]}
  [opts f]
  (when-not (ifn? f)
    (throw (ex-info (str "wrap: expected a function"
                         (when (seq opts) " after the options map")
                         ", got " (opts/type-name f))
                    {:f f}))))

(defn check-ns-target!
  "Throw unless wrap-ns was given a namespace name."
  {:malli/schema [:=> [:cat :any] :nil]}
  [ns-sym]
  (when-not (symbol? ns-sym)
    (throw (ex-info (str "wrap-ns: expected a namespace name (a symbol), got " (opts/type-name ns-sym))
                    {:ns ns-sym}))))

(defn var-fn-name
  "The name wrap shows for the function of var `v`: \"my.ns/f\"."
  {:malli/schema [:=> [:cat Var] :string]}
  [v]
  (let [{:keys [ns name]} (meta v)]
    (str (ns-name ns) "/" name)))

(def ^:private fill-keys
  #{:capture-stdout? :name :meta :record-fn :stream-fn :throw-if})

(defn- options-first?
  "Whether fill's first argument is its options map (nil counts as no options)."
  {:malli/schema [:=> [:cat :any] :boolean]}
  [first-arg]
  (or (map? first-arg) (nil? first-arg)))

(defn split-fill-args
  "fill's arguments as [opts f args]."
  {:malli/schema [:=> [:cat [:maybe [:sequential :any]]] [:tuple :map :any [:maybe [:sequential :any]]]]}
  [[first-arg & more :as arguments]]
  (if (options-first? first-arg)
    [(or first-arg {}) (first more) (rest more)]
    [{} first-arg (rest arguments)]))

(defn- callable?
  "A function, or a var holding one; not any IFn, so a map passed by mistake isn't called."
  {:malli/schema [:=> [:cat :any] :boolean]}
  [f]
  (or (fn? f) (var? f)))

(defn check-callable!
  "Throw unless `f` is callable: (fill (report x)) fails up front rather than run unrecorded."
  {:malli/schema [:=> [:cat :any] :nil]}
  [f]
  (when-not (callable? f)
    (throw (ex-info (str "fill: expected a function to call, e.g. (fill f x) or (fill (fn [] ...)), got "
                         (opts/type-name f)
                         (when (map? f) " (a map comes first only as options)"))
                    {:f f}))))

(defn- check-meta-map!
  "Throw unless fill's :meta is a map (it is the new bucket's meta, not a strategy)."
  {:malli/schema [:=> [:cat :string :any] :nil]}
  [op meta]
  (when-not (map? meta)
    (throw (ex-info (str op ": :meta must be a map, the meta of the new bucket, got "
                         (opts/type-name meta))
                    {:option :meta}))))

(defn- check-stream-fn!
  "Throw unless fill's :stream-fn is a function (of each log entry)."
  {:malli/schema [:=> [:cat :string :any] :nil]}
  [op stream-fn]
  (when-not (fn? stream-fn)
    (throw (ex-info (str op ": :stream-fn must be a function of each log entry, e.g. (fn [entry] ...), got "
                         (opts/type-name stream-fn))
                    {:option :stream-fn}))))

(defn check-fill-opts!
  "Throw unless fill's options are valid."
  {:malli/schema [:=> [:cat [:maybe :map]] [:maybe :map]]}
  [opts]
  (options/check-options! "fill" fill-keys opts {:meta check-meta-map! :stream-fn check-stream-fn!}))

(defn check-thunk!
  "Throw unless `thunk` is a function: (with-tracing vars (report x)) fails up front."
  {:malli/schema [:=> [:cat :string :any] :nil]}
  [op thunk]
  (when-not (fn? thunk)
    (throw (ex-info (str op ": expected a function of no arguments, e.g. (" op
                         " (fn [] ...)), got " (opts/type-name thunk))
                    {:thunk thunk}))))
