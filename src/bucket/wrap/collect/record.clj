(ns bucket.wrap.collect.record
  "Recording into the trace fill collects: an entry (streamed as it is
   appended, see bucket.wrap.collect.stream), a value through the trace's
   recording function, the returning: entry as wrap makes it, and what a
   call threw (once, where it was thrown). Used by bucket.wrap.collect."
  (:require [bucket.types :refer [AnyFn CallPlace FillTrace RawEntry Thrown]]
            [bucket.log.entry :as entry]
            [bucket.wrap.collect.stream :as stream]
            [bucket.wrap.entries :as entries]
            [bucket.wrap.returning :as returning]))

(defn record!
  "Append a log entry (bucket.log.entry/append `options`) to the trace, and stream it."
  {:malli/schema [:=> [:cat FillTrace [:maybe :map]] :any]}
  [{:keys [logs] :as trace} options]
  (when options
    (let [[_ now] (swap-vals! logs entry/append options)]
      (stream/stream! trace [(peek now)])
      now)))

(defn record-value!
  "Record the raw args: or printed entry `raw` through the trace's recording function."
  {:malli/schema [:=> [:cat FillTrace RawEntry] :any]}
  [trace raw]
  (record! trace (entries/or-unloggable raw (fn [] (entries/recorded (:record-fn trace) raw)))))

(defn return-entry
  "The returning: entry of the call laid out in `place`, as wrap makes it."
  {:malli/schema [:=> [:cat FillTrace CallPlace :string [:maybe AnyFn] :any] [:maybe :map]]}
  [trace place fname view value]
  (let [raw (returning/return-raw place fname value)]
    (entries/or-unloggable raw (fn [] (returning/return-data (:record-fn trace) view raw value)))))

(defn- first-sighting!
  "True the first time the trace sees `t`, so an exception is reported once, where it was thrown."
  {:malli/schema [:=> [:cat FillTrace Thrown] :boolean]}
  [trace t]
  (let [[seen-before _] (swap-vals! (:seen trace) conj t)]
    (not (contains? seen-before t))))

(defn- throw-text
  "What `t` is: \"ExceptionInfo: no price for kiwi\"."
  {:malli/schema [:=> [:cat Thrown] :string]}
  [t]
  (str (-> t
           class
           .getSimpleName)
       (when-let [message (ex-message t)] (str ": " message))))

(defn record-throw!
  "Record what `t` is (in the body, where it was thrown) and the <-- entry."
  {:malli/schema [:=> [:cat FillTrace CallPlace :string Thrown] :any]}
  [trace place fname t]
  (when (first-sighting! trace t)
    (record! trace {:level :error :depth (:body-depth place) :value (str "threw " (throw-text t))}))
  (record! trace (assoc (entries/exit-entry place fname (throw-text t)) :threw? true)))
