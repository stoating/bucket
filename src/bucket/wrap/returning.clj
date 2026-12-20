(ns bucket.wrap.returning
  "What the returning: entry of a traced call holds, shared by wrap (through
   bucket.wrap.recorder) and fill (through bucket.wrap.collect): the value
   or its :bucket/show-return view, the note when the call only hands up
   what its last nested call returned, and handing the value up to the
   calling traced call. Built on bucket.wrap.entries."
  (:require [bucket.core.type :as type]
            [bucket.wrap.entries :as entries]
            [bucket.wrap.snapshot :as snapshot]))

(defn show-return-of
  "The :bucket/show-return metadata of `f`, or nil."
  [f]
  (-> f
      meta
      :bucket/show-return))

(defn view-of
  "`(view value)`, or `value` when there is no view."
  [view value]
  (if view
    (view value)
    value))

(defn passed-on?
  "Does a call returning `value` only hand up what its last nested call returned? Collections only."
  [returned-inside value]
  (and (coll? value)
       (identical? value @returned-inside)))

(defn noted-passed?
  "May the returning: entry be replaced by the passing note?"
  [returned-inside value]
  (passed-on? returned-inside value))

(defn hand-up!
  "Leave what this call returned (nil when it threw) for the calling traced call."
  [caller-returns value]
  (when caller-returns
    (reset! caller-returns value)))

(defn return-raw
  "The raw returning: entry of the call laid out in `place`."
  [{:keys [body-depth returned-inside]} fname value]
  (cond-> (entries/raw-entry :return body-depth fname value)
    (noted-passed? returned-inside value) (assoc :passed? true)))

(defn return-data
  "The returning: entry of a call returning `value`, or nil when `record-fn`
   leaves it out. A view that throws records :unloggable: the call itself succeeded."
  [record-fn view raw value]
  (let [[shown failure] (type/attempt (fn [] (view-of view value)))
        raw (assoc raw :kind :return)]
    (if failure
      (assoc raw :value nil :unloggable (snapshot/unloggable failure))
      (entries/recorded record-fn (assoc raw :value shown)))))
