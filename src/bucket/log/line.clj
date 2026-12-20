(ns bucket.log.line
  "The text printed for one log entry: a recorded entry's data as its line
   (--> f, args: [...], returning: ..., <-- f (caller)), any other entry's
   message. Values are pretty-printed within their limits
   (bucket.log.limit). Used by bucket.log.shape.parts/render."
  (:require [bucket.types :refer [LogEntry]]
            [bucket.core.type :as type]
            [bucket.log.entry :as entry]
            [bucket.log.limit :as limit]
            [clojure.pprint :as pp]
            [clojure.string :as str]))

(def args-label "args: ")

(def return-label "returning: ")

(defn- pretty-text
  "`value` pretty-printed, without the trailing newline."
  {:malli/schema [:=> [:cat :any] :string]}
  [value]
  (-> value
      pp/pprint
      with-out-str
      str/trimr))

(defn- align-under-label
  "`text` with its continuation lines indented to line up after `label`."
  {:malli/schema [:=> [:cat :string :string] :string]}
  [label text]
  (let [pad (->> " "
                 (repeat (count label))
                 (apply str))]
    (->> text
         str/split-lines
         (str/join (str "\n" pad)))))

(defn unloggable
  "The line for a value whose rendering threw: <label> <could not be logged: Class>."
  {:malli/schema [:=> [:cat :string :string] :string]}
  [label class-name]
  (str label "<could not be logged: " class-name ">"))

(defn- value-line
  "`label` and the entry's value pretty-printed within its limits, continuation lines aligned."
  {:malli/schema [:=> [:cat :string LogEntry] :string]}
  [label {:keys [value limits]}]
  (let [[text failure] (type/attempt (fn [] (limit/render value
                                                          (limit/layer (limit/resolve-limits) limits)
                                                          identity
                                                          pretty-text)))]
    (if failure
      (unloggable label (-> failure class .getSimpleName))
      (str label (align-under-label label text)))))

(defn- labeled-line
  "The args: or returning: line: its note, :unloggable, or its value."
  {:malli/schema [:=> [:cat :string LogEntry] :string]}
  [label {:keys [note] :as entry}]
  (cond
    note                (str label note)
    (:unloggable entry) (unloggable label (:unloggable entry))
    :else               (value-line label entry)))

(defn line
  "The text printed for `entry`: its recorded data as a line, or its message."
  {:malli/schema [:=> [:cat LogEntry] :any]}
  [{:keys [kind caller threw? value] :as entry}]
  (case kind
    :enter  (str "--> " (:fn entry))
    :exit   (entry/exit-message (:fn entry) caller threw?)
    :args   (labeled-line args-label entry)
    :return (labeled-line return-label entry)
    value))
