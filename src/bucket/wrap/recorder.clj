(ns bucket.wrap.recorder
  "How wrap records one call: the options bucket.wrap gives
   monad.instrument/traced. Each event of a call becomes a log entry with a
   :kind (:enter, :args, :output, :return, :exit) and a :depth; the args:,
   printed and returning: entries go through the recording function
   (bucket.record) and hold a `snapshot` of their value. bucket.wrap.trace's
   fill records its calls with the same builders."
  (:require [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [bucket.record.standard :as record]
            [clojure.walk :as walk]))

;;; what an entry keeps of a value

(def ^:private reference-tags
  "The tag a reference type is recorded with, in front of its value."
  [[clojure.lang.Atom 'atom]
   [clojure.lang.Ref 'ref]
   [clojure.lang.Agent 'agent]])

(defn- reference-tag
  "The tag `x` is recorded with when it is a reference type, else nil."
  [x]
  (if (volatile? x)
    'volatile
    (some (fn [[reference-class tag]] (when (instance? reference-class x) tag))
          reference-tags)))

(defn- array?
  [x]
  (and (some? x) (.isArray (class x))))

(declare snapshot)

(defn- frozen
  "A mutable value as it is now: #atom {:n 1}, an array as a vector, a StringBuilder as its text."
  [limits x]
  (cond
    (reference-tag x)           (tagged-literal (reference-tag x) (snapshot @x limits))
    (array? x)                  (snapshot (vec x) limits)
    (instance? StringBuilder x) (str x)
    :else                       x))

(defn- copied
  "A copy of `value`: whole, or cut to a recording function's `limits`."
  [value limits]
  (let [resolved (limit/resolve-limits)]
    (if (nil? limits)
      (limit/kept value resolved)
      (limit/limit value (merge (select-keys resolved [:realize]) limits)))))

(defn snapshot
  "`value` as a log entry keeps it: copied, mutable values frozen, secrets
   redacted, so nothing printing it later can leak one or see a later state.
   May throw while realizing."
  ([value] (snapshot value nil))
  ([value limits]
   (->> (copied value limits)
        (walk/postwalk (partial frozen limits))
        secret/redact
        secret/redact-likely)))

(defn- unloggable
  "The class name of `failure`, as an entry's :unloggable says it."
  [failure]
  (-> failure class .getSimpleName))

(defn recorded
  "The entry `record-fn` makes of `raw`, holding a snapshot; nil when it
   leaves it out. A record-fn that throws records :unloggable."
  [record-fn raw]
  (let [[kept failure] (type/attempt (fn [] ((or record-fn record/default-record-fn) raw)))]
    (cond
      failure     (assoc raw :value nil :unloggable (unloggable failure))
      (nil? kept) nil
      :else       (-> kept
                      (assoc :value (snapshot (:value kept) (:limits kept)))
                      (dissoc :limits)
                      (merge (select-keys raw [:kind :fn :depth]))))))

;;; what the returning: line shows

(def ^:dynamic *nested-return*
  "While a traced call runs: an atom where its nested traced calls leave what they return."
  nil)

(defn show-return-of
  "The :bucket/show-return metadata of `f`, or nil."
  [f]
  (-> f
      meta
      :bucket/show-return))

(defn passed-on?
  "Does a call returning `value` only hand up what its last nested call returned? Collections only."
  [returned-inside value]
  (and (coll? value)
       (identical? value @returned-inside)))

(defn hand-up!
  "Leave what this call returned (nil when it threw) for the calling traced call."
  [caller-returns value]
  (when caller-returns
    (reset! caller-returns value)))

(defn view-of
  "`(view value)`, or `value` when there is no view."
  [view value]
  (if view
    (view value)
    value))

(defn noted-passed?
  "May the returning: entry be replaced by the passing note?"
  [returned-inside value]
  (passed-on? returned-inside value))

(defn return-data
  "The returning: entry of a call returning `value`, or nil when `record-fn`
   leaves it out. A view that throws records :unloggable: the call itself succeeded."
  [record-fn view raw value]
  (let [[shown failure] (type/attempt (fn [] (view-of view value)))
        raw (assoc raw :kind :return)]
    (if failure
      (assoc raw :value nil :unloggable (unloggable failure))
      (recorded record-fn (assoc raw :value shown)))))

;;; the layout of one call

(defn layout
  "Where a call's entries go: :call-depth, :body-depth, :caller, and the atoms of `passed-on?`."
  [logs]
  (let [call-depth (entry/next-depth logs)]
    {:call-depth call-depth
     :body-depth (inc call-depth)
     :caller entry/*caller*
     :returned-inside (atom nil)
     :caller-returns *nested-return*}))

;;; the entries of one call, shared by wrap (through `entry`) and fill

(defn or-unloggable
  "The entry `make` returns, or `raw` marked :unloggable when making it throws."
  [raw make]
  (let [[made failure] (type/attempt make)]
    (if failure
      (assoc raw :value nil :unloggable (unloggable failure))
      made)))

(defn raw-entry
  "A value of the call (:args, :output or :return) as a recording function sees it."
  [kind depth fname value]
  {:kind kind :fn fname :depth depth :value value})

(defn return-raw
  "The raw returning: entry of the call laid out in `place`."
  [{:keys [body-depth returned-inside]} fname value]
  (cond-> (raw-entry :return body-depth fname value)
    (noted-passed? returned-inside value) (assoc :passed? true)))

(defn enter-entry
  "The --> entry of the call laid out in `place`."
  [{:keys [call-depth]} fname]
  {:kind :enter
   :fn fname
   :value nil
   :depth call-depth
   :call (entry/call-marker :enter fname)})

(defn exit-entry
  "The <-- entry of the call laid out in `place`; `error` says why it failed."
  ([place fname]
   (exit-entry place fname nil))
  ([{:keys [call-depth caller]} fname error]
   (cond-> {:kind :exit
            :fn fname
            :value nil
            :depth call-depth
            :call (entry/call-marker :exit fname error)}
     caller (assoc :caller caller))))

(defn- returned
  "The :return event: the returning: entry, after handing the value up."
  [place fname value view record-fn]
  (let [made (return-data record-fn view (return-raw place fname value) value)]
    (hand-up! (:caller-returns place) value)
    made))

(defn- exited
  "The :exit event: the <-- entry; a call that failed hands nothing up."
  [place fname failure]
  (when failure
    (hand-up! (:caller-returns place) nil))
  (exit-entry place fname (some-> failure error-entry/describe-all)))

(defn entry
  "traced's :entry: each event of the call of `fname` as a log entry, or nil when left out."
  [{:keys [body-depth] :as place} fname view record-fn]
  (fn [[kind detail failure]]
    (case kind
      :enter  (enter-entry place detail)
      :args   (recorded record-fn (raw-entry :args body-depth fname (vec detail)))
      :output (recorded record-fn (raw-entry :output body-depth fname detail))
      :return (returned place fname detail view record-fn)
      :exit   (exited place detail failure))))

;;; running the call

(defn- hiding-marked
  "Call (run args) with the secrets marked in `args` hidden from new entries.
   The arguments stay marked: unwrapping them is the step's choice."
  [run args]
  (let [[_ revealed] (secret/reveal-all (vec args))]
    (if (empty? revealed)
      (run args)
      (secret/with-revealed revealed (fn [] (run args))))))

(defn inside
  "Call `thunk` as the body of the call laid out in `place`: nested traced calls nest under it."
  [{:keys [body-depth returned-inside]} fname thunk]
  (binding [*nested-return* returned-inside
            entry/*depth* body-depth
            entry/*caller* fname]
    (thunk)))

(defn around
  "traced's :around: `inside` the call, its marked arguments hidden from what is recorded."
  [place fname]
  (fn [run args]
    (inside place fname (fn [] (hiding-marked run args)))))

(defn result
  "traced's :result: a bucket as it is, anything else grabbed."
  [grab value]
  (if (type/bucket? value)
    value
    (grab value)))
