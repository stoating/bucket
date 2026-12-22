(ns bucket.log.line
  "The text printed for one log entry: a recorded entry's data as its line
   (--> f, args: [...], returning: ..., <-- f (caller)), any other entry's
   message. Values are pretty-printed within their limits
   (bucket.log.limit); the --> and <-- lines can be made by functions of
   your own. Used by bucket.log.shape.parts/rendered."
  (:require [bucket.types :refer [LineFns LogEntry]]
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

(defn enter-line
  "The standard --> line of a traced call's :enter entry: --> f."
  {:malli/schema [:=> [:cat LogEntry] :string]}
  [entry]
  (str "--> " (:fn entry)))

(defn exit-line
  "The standard <-- line of a traced call's :exit entry: <-- f, <-- f (caller), <-- f (caller, threw)."
  {:malli/schema [:=> [:cat LogEntry] :string]}
  [{:keys [caller threw?] :as entry}]
  (entry/exit-message (:fn entry) caller threw?))

(defn line
  "The text printed for `entry`: its recorded data as a line, or its message. The --> and <-- lines are
   made by `enter-fn` and `exit-fn` (default `enter-line`, `exit-line`)."
  {:malli/schema [:=> [:cat LineFns LogEntry] :any]}
  [{:keys [enter-fn exit-fn] :or {enter-fn enter-line exit-fn exit-line}} {:keys [kind value] :as entry}]
  (case kind
    :enter  (enter-fn entry)
    :exit   (exit-fn entry)
    :args   (labeled-line args-label entry)
    :return (labeled-line return-label entry)
    value))
