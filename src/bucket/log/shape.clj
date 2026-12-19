(ns bucket.log.shape
  "Log functions: what of a bucket's logs is printed, and how. bucket.log is
   the public front door. `render` turns recorded entries into lines:

   {:kind :enter  :fn \"f\"}                          --> f
   {:kind :args   :fn \"f\" :value [1]}               args: [1]
   {:kind :output :fn \"f\" :value \"hi\"}              hi
   {:kind :return :fn \"f\" :value 2}                 returning: 2
   {:kind :exit   :fn \"f\" :caller \"g\"}             <-- f (g)
   {:kind :skip   :fn \"g\" :value \"skipped pass g...\"} skipped pass g..."
  (:require [bucket.core.type :as type]
            [bucket.log.entry :as entry]
            [bucket.log.filter :as filter]
            [bucket.log.limit :as limit]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [bucket.util.entries :as entries :refer [each pipeline]]
            [bucket.util.format :as format]
            [bucket.opts :as opts]))

;;; putting parts together


;;; choosing entries

(def kinds
  "The kinds of recorded entries."
  [:enter :args :output :return :exit :skip])

(defn without
  "A log function leaving out the entries of `kinds`: (without :args :return)."
  [& left-out]
  (entries/without "log/without" kinds left-out))

(defn only
  "bucket.log/only: keep the entries meeting every criterion."
  [& args]
  (let [criteria (opts/keyword-args "log/only" args)]
    (filter/check-criteria! "log/only" criteria)
    (fn [logs]
      (filter/keep-matching logs criteria))))

;;; the returning: line

(def passing-note
  "What a returning: line shows when the call only hands up its last nested call's value."
  "(passing previous result)")

(def note-passed
  "bucket.log/note-passed: `passing-note` in place of handed-up values."
  (each (fn [entry]
          (if (and (= :return (:kind entry)) (:passed? entry))
            (assoc entry :note passing-note)
            entry))))

;;; size limits

(def limited-kinds
  "The kinds whose values `limited` cuts down."
  [:args :return])

(defn limited
  "bucket.log/limited: cut args: and returning: values (or only `kind`'s) to `limits`."
  ([limits] (limited nil limits))
  ([kind limits]
   (when kind (opts/check-choice! "log/limited" :kind limited-kinds kind))
   (limit/check! "log/limited" :limits limits)
   (let [cut? (if kind #{kind} (set limited-kinds))]
     (each (fn [entry]
             (if (cut? (:kind entry))
               (update entry :limits limit/layer limits)
               entry))))))

;;; rendering

(def args-label "args: ")

(def return-label "returning: ")

(defn- pretty-text
  "`value` pretty-printed, without the trailing newline."
  [value]
  (-> value
      pp/pprint
      with-out-str
      str/trimr))

(defn- align-under-label
  "`text` with its continuation lines indented to line up after `label`."
  [label text]
  (let [pad (->> " "
                 (repeat (count label))
                 (apply str))]
    (->> text
         str/split-lines
         (str/join (str "\n" pad)))))

(defn unloggable
  "The line for a value whose rendering threw: <label> <could not be logged: Class>."
  [label class-name]
  (str label "<could not be logged: " class-name ">"))

(defn- value-line
  "`label` and the entry's value pretty-printed within its limits, continuation lines aligned."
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
  [label {:keys [note] :as entry}]
  (cond
    note                (str label note)
    (:unloggable entry) (unloggable label (:unloggable entry))
    :else               (value-line label entry)))

(defn line
  "The text printed for `entry`: its recorded data as a line, or its message."
  [{:keys [kind caller threw? value] :as entry}]
  (case kind
    :enter  (str "--> " (:fn entry))
    :exit   (entry/exit-message (:fn entry) caller threw?)
    :args   (labeled-line args-label entry)
    :return (labeled-line return-label entry)
    value))

(def render
  "bucket.log/render: every entry's message as the text printed. Run it after the parts reading recorded data."
  (each (fn [entry]
          (assoc entry :value (line entry)))))

(defn indented
  "bucket.log/indented: each entry's :indent, `spacing` spaces per :depth."
  [spacing]
  (when-not (nat-int? spacing)
    (throw (ex-info (str "log/indented: the spacing must be a non-negative integer (spaces per nesting level), got "
                         (pr-str spacing))
                    {:option :spacing :value spacing})))
  (each (fn [entry]
          (assoc entry :indent (* spacing (:depth entry 0))))))

;;; the standard

(defn- per-kind-limits?
  "Are standard's :limits given per kind, as {:args {...} :return {...}}?"
  [limits]
  (and (map? limits)
       (seq limits)
       (every? (set limited-kinds) (keys limits))))

(defn- check-standard-opts!
  "Throw unless standard's options are valid."
  [{:keys [limits note-passed? spacing] :as options}]
  (opts/check! "log/standard" #{:limits :note-passed? :spacing} options)
  (when (and (contains? options :spacing) (not (nat-int? spacing)))
    (throw (ex-info (str "log/standard: :spacing must be a non-negative integer (spaces per nesting level), got "
                         (pr-str spacing))
                    {:option :spacing :value spacing})))
  (when (and (contains? options :note-passed?) (not (boolean? note-passed?)))
    (throw (ex-info (str "log/standard: :note-passed? must be true or false, got " (pr-str note-passed?))
                    {:option :note-passed? :value note-passed?})))
  (if (per-kind-limits? limits)
    (doseq [[kind kind-limits] limits]
      (limit/check! "log/standard" kind kind-limits))
    (when (contains? options :limits)
      (limit/check! "log/standard" :limits limits)))
  options)

(defn- limit-parts
  "The `limited` parts for standard's :limits."
  [limits]
  (if (per-kind-limits? limits)
    (mapv (fn [[kind kind-limits]] (limited kind kind-limits)) limits)
    [(limited limits)]))

(defn standard
  "bucket.log/standard: note-passed, limited, render, indented."
  [& args]
  (let [{:keys [limits note-passed? spacing] :or {note-passed? true spacing format/spacing} :as options}
        (opts/keyword-args "log/standard" args)]
    (check-standard-opts! options)
    (apply pipeline (cond-> []
                      note-passed?                   (conj note-passed)
                      (contains? options :limits)    (into (limit-parts limits))
                      true                           (conj render (indented spacing))))))

(def default-log-fn
  "What spill and bucket.log/print run when given no log function."
  (standard))

(defn check-log-fn!
  "Throw unless `log-fn`, a :log-fn option of `op`, is nil or a function."
  [op log-fn]
  (when-not (or (nil? log-fn) (ifn? log-fn))
    (throw (ex-info (str op ": :log-fn must be a function of the log entries, got "
                         (type/type-name log-fn))
                    {:option :log-fn})))
  log-fn)

(defn shown
  "`sink` with its logs as `log-fn` (default `default-log-fn`) shows them."
  [log-fn sink]
  (let [show (or log-fn default-log-fn)]
    (->> sink
         entry/logs-of
         vec
         show
         (entry/with-logs sink))))
