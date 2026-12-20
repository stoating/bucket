(ns bucket.wrap.collect.record
  "Recording into the trace fill collects: an entry, a value through the
   trace's recording function, the returning: entry as wrap makes it, and
   what a call threw (once, where it was thrown). Used by
   bucket.wrap.collect."
  (:require [bucket.log.entry :as entry]
            [bucket.wrap.entries :as entries]
            [bucket.wrap.returning :as returning]))

(defn record!
  "Append a log entry (bucket.log.entry/append `options`) to the trace."
  [{:keys [logs]} options]
  (when options
    (swap! logs entry/append options)))

(defn record-value!
  "Record the raw args: or printed entry `raw` through the trace's recording function."
  [trace raw]
  (record! trace (entries/or-unloggable raw (fn [] (entries/recorded (:record-fn trace) raw)))))

(defn return-entry
  "The returning: entry of the call laid out in `place`, as wrap makes it."
  [trace place fname view value]
  (let [raw (returning/return-raw place fname value)]
    (entries/or-unloggable raw (fn [] (returning/return-data (:record-fn trace) view raw value)))))

(defn- first-sighting!
  "True the first time the trace sees `t`, so an exception is reported once, where it was thrown."
  [trace t]
  (let [[seen-before _] (swap-vals! (:seen trace) conj t)]
    (not (contains? seen-before t))))

(defn- throw-text
  "What `t` is: \"ExceptionInfo: no price for kiwi\"."
  [t]
  (str (-> t
           class
           .getSimpleName)
       (when-let [message (ex-message t)] (str ": " message))))

(defn record-throw!
  "Record what `t` is (in the body, where it was thrown) and the <-- entry."
  [trace place fname t]
  (when (first-sighting! trace t)
    (record! trace {:level :error :depth (:body-depth place) :value (str "threw " (throw-text t))}))
  (record! trace (assoc (entries/exit-entry place fname (throw-text t)) :threw? true)))
