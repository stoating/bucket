(ns bucket.wrap.recorder
  "How wrap records one call: the options bucket.wrap gives
   monad.instrument/traced.

   traced reports the events of a call ([:enter name], [:args args],
   [:output line], [:return value], [:exit name]); `entry` turns each into a
   bucket log entry holding data, with a :kind:

   {:kind :enter  :fn \"f\"}                     at the caller's depth
   {:kind :args   :fn \"f\" :value [1]}          the body, one level deeper
   {:kind :output :fn \"f\" :value \"printed\"}
   ...                                          wrapped calls made inside f nest here
   {:kind :return :fn \"f\" :value 2}          :passed? true when f only handed up a value
   {:kind :exit   :fn \"f\" :caller \"g\"}          :caller when f was called from another traced call

   The args:, printed and returning: entries pass through the recording
   function (bucket.record, `recorded`), which may change their value, cut
   it, or leave the entry out; --> and <-- are always recorded. What is
   printed of the entries is the log function's choice (bucket.log). Values
   are recorded as `snapshot` makes them: nothing secret, nothing that can
   change later.
   `around` runs the call itself: secrets in its arguments are hidden from
   what is recorded, and nested traced calls start at the body's depth.

   A returning: entry holds the function's own view of its value when it has
   one (`show-return-of`), else the value, and :passed? when the call only
   hands up what its last nested traced call returned (`noted-passed?`); the
   standard log function then shows a note instead. bucket.wrap.trace's fill
   records its calls with the same functions.

   Entries hold nesting levels (:depth), not spaces: printing turns each
   level into spaces (bucket.log/standard's :spacing)."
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
  "A mutable value as it is now: a reference type as its tag and value,
   #atom {:n 1} (the value recorded like any other, within `limits`), an
   array as a vector, a StringBuilder as its text. Anything else as it is."
  [limits x]
  (cond
    (reference-tag x)           (tagged-literal (reference-tag x) (snapshot @x limits))
    (array? x)                  (snapshot (vec x) limits)
    (instance? StringBuilder x) (str x)
    :else                       x))

(defn- copied
  "A copy of `value`: whole, lazy parts realized as `*limits*`'s :realize
   allows (bucket.log.limit/kept); or, given `limits` (a recording
   function's), cut to them, their :realize over `*limits*`'."
  [value limits]
  (let [resolved (limit/resolve-limits)]
    (if (nil? limits)
      (limit/kept value resolved)
      (limit/limit value (merge (select-keys resolved [:realize]) limits)))))

(defn snapshot
  "`value` as a log entry keeps it, so nothing that prints the entry later
   can leak a secret or see a later state: `copied` (whole, or within
   `limits`), mutable values `frozen`, marked secrets, revealed secret text
   and flagged keys redacted, and what likely is a secret
   (bucket.log.secret/redact-likely). May throw while realizing."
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
  "The entry recorded for the raw entry `raw` ({:kind :fn :depth :value}):
   as `record-fn` (default bucket.record/standard's) returns it, its :value
   kept as `snapshot` keeps it, within the :limits it set; nil when it left
   the entry out. Its kind, function and depth stay `raw`'s. A record-fn that
   throws records only the exception's class (:unloggable); a snapshot that
   throws (realizing) throws."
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
  "While a traced call (wrap or fill) runs: an atom where the traced calls
   it makes leave what they returned, last one wins, so the call can tell
   when it only hands that value up. nil outside traced calls."
  nil)

(defn show-return-of
  "The function choosing what `f`'s returning: entry holds: the
   :bucket/show-return metadata of `f` (a var, or a function with metadata),
   else nil (the value itself)."
  [f]
  (-> f
      meta
      :bucket/show-return))

(defn passed-on?
  "Does a call returning `value` only hand up what its last nested traced
   call returned (left in the atom `returned-inside`)? Only collections
   count: a plain value like nil or 3 is always shown."
  [returned-inside value]
  (and (coll? value)
       (identical? value @returned-inside)))

(defn hand-up!
  "Tell the calling traced call (`caller-returns`, its *nested-return*
   atom, or nil at the top) what this call returned; nil when it threw."
  [caller-returns value]
  (when caller-returns
    (reset! caller-returns value)))

(defn view-of
  "What the returning: entry holds of `value`: (view value), or the value
   itself when there is no view. Throws when the view does."
  [view value]
  (if view
    (view value)
    value))

(defn noted-passed?
  "May the returning: entry of a call returning `value` be replaced by the
   passing note? Only for a value handed up (see `passed-on?`), with a view
   or without: the value is the one already shown below it."
  [returned-inside value]
  (passed-on? returned-inside value))

(defn return-data
  "The returning: entry of a call returning `value`, from `raw` (its :fn and
   :depth, and :passed? true when it only hands up a nested call's value):
   what `view` shows of the value (see `view-of`), `recorded` by
   `record-fn`; nil when it left the entry out. A view that throws records
   only its exception's class (:unloggable), since the call itself
   succeeded; a snapshot that throws fails the call."
  [record-fn view raw value]
  (let [[shown failure] (type/attempt (fn [] (view-of view value)))
        raw (assoc raw :kind :return)]
    (if failure
      (assoc raw :value nil :unloggable (unloggable failure))
      (recorded record-fn (assoc raw :value shown)))))

;;; the layout of one call

(defn layout
  "Where the entries of a call go, for a call bucket whose logs are `logs`:
   :call-depth for --> and <--, :body-depth for everything between, and
   :caller, the function the <-- line returns to (bucket.log.entry/*caller*).
   Also the atoms of `passed-on?`: :returned-inside, where the call's nested
   traced calls leave their values, and :caller-returns, where this call
   leaves its own (the caller's, or nil at the top)."
  [logs]
  (let [call-depth (entry/next-depth logs)]
    {:call-depth call-depth
     :body-depth (inc call-depth)
     :caller entry/*caller*
     :returned-inside (atom nil)
     :caller-returns *nested-return*}))

;;; the entries of one call, shared by wrap (through `entry`) and fill

(defn or-unloggable
  "The entry `make` returns, or `raw` marked :unloggable when making it throws
   (realizing a value): fill records it so, and the call goes on."
  [raw make]
  (let [[made failure] (type/attempt make)]
    (if failure
      (assoc raw :value nil :unloggable (unloggable failure))
      made)))

(defn raw-entry
  "A value of the call of `fname` as a recording function sees it: :args,
   :output or :return, at `depth`."
  [kind depth fname value]
  {:kind kind :fn fname :depth depth :value value})

(defn return-raw
  "The raw returning: entry of the call laid out in `place`, :passed? when it
   only hands up what its last nested traced call returned."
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
  "The <-- entry of the call laid out in `place`; `error` says why it failed,
   or is nil."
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
  "The :return event: the returning: entry, and the value handed up to the
   calling traced call."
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
  "A function turning each event of the call of `fname` into a log entry
   (options for bucket.log.entry/append), or nil when `record-fn` (nil: the
   standard one) leaves it out. The returning: entry holds what `view` (the
   function's own, or nil) shows of the value."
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
  "Call (run args) with the secrets marked in `args` hidden from new log
   and error entries while it runs (see bucket.log.secret/*revealed*). The
   arguments stay marked: unwrapping them is the step's choice
   (bucket.wrap/step's :unmark-args)."
  [run args]
  (let [[_ revealed] (secret/reveal-all (vec args))]
    (if (empty? revealed)
      (run args)
      (secret/with-revealed revealed (fn [] (run args))))))

(defn inside
  "Call `thunk` as the body of the call of `fname` laid out in `place`: traced
   calls made in it nest under this one (bucket.log.entry/*depth* and
   *caller*) and leave what they return in its :returned-inside."
  [{:keys [body-depth returned-inside]} fname thunk]
  (binding [*nested-return* returned-inside
            entry/*depth* body-depth
            entry/*caller* fname]
    (thunk)))

(defn around
  "How wrap's call runs (traced's :around): `inside` the call, with the
   secrets marked in its arguments hidden from everything recorded meanwhile."
  [place fname]
  (fn [run args]
    (inside place fname (fn [] (hiding-marked run args)))))

(defn result
  "f's return value as a bucket (traced's :result): a bucket as it is, so its
   logs and errors are kept; anything else grabbed with `grab`."
  [grab value]
  (if (type/bucket? value)
    value
    (grab value)))
