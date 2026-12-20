(ns bucket.wrap.recorder
  "How wrap records one call: the options bucket.wrap.call gives
   monad.instrument/traced. Each event of the call (:enter, :args, :output,
   :return, :exit) becomes a log entry (`entry`), its body runs nested
   with the marked arguments hidden (`around`), and what it returns is a
   bucket (`result`). The entries themselves are made in
   bucket.wrap.entries, which fill shares."
  (:require [bucket.types :refer [AnyFn Bucket CallPlace ErrorValue RecordFn TraceEvent]]
            [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.secret :as secret]
            [bucket.wrap.entries :as entries]
            [bucket.wrap.returning :as returning]))

(defn- returned
  "The :return event: the returning: entry, after handing the value up."
  {:malli/schema [:=> [:cat CallPlace :string :any [:maybe AnyFn] [:maybe RecordFn]] [:maybe :map]]}
  [place fname value view record-fn]
  (let [made (returning/return-data record-fn view (returning/return-raw place fname value) value)]
    (returning/hand-up! (:caller-returns place) value)
    made))

(defn- exited
  "The :exit event: the <-- entry; a call that failed hands nothing up."
  {:malli/schema [:=> [:cat CallPlace :string [:maybe [:sequential ErrorValue]]] :map]}
  [place fname failure]
  (when failure
    (returning/hand-up! (:caller-returns place) nil))
  (entries/exit-entry place fname (some-> failure error-entry/describe-all)))

(defn entry
  "traced's :entry: each event of the call of `fname` as a log entry, or nil when left out."
  {:malli/schema [:=> [:cat CallPlace :string [:maybe AnyFn] [:maybe RecordFn]] [:=> [:cat TraceEvent] :any]]}
  [{:keys [body-depth] :as place} fname view record-fn]
  (fn [[kind detail failure]]
    (case kind
      :enter  (entries/enter-entry place detail)
      :args   (entries/recorded record-fn (entries/raw-entry :args body-depth fname (vec detail)))
      :output (entries/recorded record-fn (entries/raw-entry :output body-depth fname detail))
      :return (returned place fname detail view record-fn)
      :exit   (exited place detail failure))))

(defn- hiding-marked
  "Call (run args) with the secrets marked in `args` hidden from new entries.
   The arguments stay marked: unwrapping them is the step's choice."
  {:malli/schema [:=> [:cat AnyFn [:maybe [:sequential :any]]] :any]}
  [run args]
  (let [[_ revealed] (secret/reveal-all (vec args))]
    (if (empty? revealed)
      (run args)
      (secret/with-revealed revealed (fn [] (run args))))))

(defn around
  "traced's :around: `inside` the call, its marked arguments hidden from what is recorded."
  {:malli/schema [:=> [:cat CallPlace :string] [:=> [:cat AnyFn [:maybe [:sequential :any]]] :any]]}
  [place fname]
  (fn [run args]
    (entries/inside place fname (fn [] (hiding-marked run args)))))

(defn result
  "traced's :result: a bucket as it is, anything else grabbed."
  {:malli/schema [:=> [:cat AnyFn :any] Bucket]}
  [grab value]
  (if (type/bucket? value)
    value
    (grab value)))
