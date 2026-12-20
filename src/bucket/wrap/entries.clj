(ns bucket.wrap.entries
  "The entries of one traced call, shared by wrap (through
   bucket.wrap.recorder) and fill (through bucket.wrap.collect): where they
   go (`layout`, `inside`), the --> and <-- entries, and the args: and
   printed entries, each made by the recording function (bucket.record)
   and holding a snapshot of its value (bucket.wrap.snapshot). The
   returning: entry is built on them in bucket.wrap.returning."
  (:require [bucket.types :refer [CallPlace LogEntry RawEntry RecordFn Thunk]]
            [bucket.core.type :as type]
            [bucket.log.entry :as entry]
            [bucket.record.standard :as record]
            [bucket.wrap.snapshot :as snapshot]))

(def ^:dynamic *nested-return*
  "While a traced call runs: an atom where its nested traced calls leave what they return."
  nil)

(defn layout
  "Where a call's entries go: :call-depth, :body-depth, :caller, and the atoms of bucket.wrap.returning/passed-on?."
  {:malli/schema [:=> [:cat [:sequential LogEntry]] CallPlace]}
  [logs]
  (let [call-depth (entry/next-depth logs)]
    {:call-depth call-depth
     :body-depth (inc call-depth)
     :caller entry/*caller*
     :returned-inside (atom nil)
     :caller-returns *nested-return*}))

(defn inside
  "Call `thunk` as the body of the call laid out in `place`: nested traced calls nest under it."
  {:malli/schema [:=> [:cat CallPlace :string Thunk] :any]}
  [{:keys [body-depth returned-inside]} fname thunk]
  (binding [*nested-return* returned-inside
            entry/*depth* body-depth
            entry/*caller* fname]
    (thunk)))

(defn enter-entry
  "The --> entry of the call laid out in `place`."
  {:malli/schema [:=> [:cat CallPlace :string] :map]}
  [{:keys [call-depth]} fname]
  {:kind :enter
   :fn fname
   :value nil
   :depth call-depth
   :call (entry/call-marker :enter fname)})

(defn exit-entry
  "The <-- entry of the call laid out in `place`; `error` says why it failed."
  {:malli/schema [:function
                 [:=> [:cat CallPlace :string] :map]
                 [:=> [:cat CallPlace :string [:maybe :string]] :map]]}
  ([place fname]
   (exit-entry place fname nil))
  ([{:keys [call-depth caller]} fname error]
   (cond-> {:kind :exit
            :fn fname
            :value nil
            :depth call-depth
            :call (entry/call-marker :exit fname error)}
     caller (assoc :caller caller))))

(defn raw-entry
  "A value of the call (:args, :output or :return) as a recording function sees it."
  {:malli/schema [:=> [:cat [:enum :args :output :return] nat-int? [:maybe :string] :any] RawEntry]}
  [kind depth fname value]
  {:kind kind :fn fname :depth depth :value value})

(defn or-unloggable
  "The entry `make` returns, or `raw` marked :unloggable when making it throws."
  {:malli/schema [:=> [:cat RawEntry Thunk] [:maybe :map]]}
  [raw make]
  (let [[made failure] (type/attempt make)]
    (if failure
      (assoc raw :value nil :unloggable (snapshot/unloggable failure))
      made)))

(defn recorded
  "The entry `record-fn` makes of `raw`, holding a snapshot; nil when it
   leaves it out. A record-fn that throws records :unloggable."
  {:malli/schema [:=> [:cat [:maybe RecordFn] RawEntry] [:maybe :map]]}
  [record-fn raw]
  (let [[kept failure] (type/attempt (fn [] ((or record-fn record/default-record-fn) raw)))]
    (cond
      failure     (assoc raw :value nil :unloggable (snapshot/unloggable failure))
      (nil? kept) nil
      :else       (-> kept
                      (assoc :value (snapshot/snapshot (:value kept) (:limits kept)))
                      (dissoc :limits)
                      (merge (select-keys raw [:kind :fn :depth]))))))
