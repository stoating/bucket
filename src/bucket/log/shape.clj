(ns bucket.log.shape
  "Log functions: what of a bucket's logs is printed, and how. bucket.log is
   the public front door.

   A log function takes a vector of log entries and returns the entries to
   print. spill and bucket.log/print run one on the logs before printing them
   (`standard` unless given another); the bucket itself keeps every entry.

   wrap, fill and skipped steps record entries holding data, with a :kind
   (see bucket.wrap.recorder). `render` turns each into the line printed:

   {:kind :enter  :fn \"f\"}                          --> f
   {:kind :args   :fn \"f\" :value [1]}               args: [1]
   {:kind :output :fn \"f\" :value \"hi\"}              hi
   {:kind :return :fn \"f\" :value 2}                 returning: 2
   {:kind :exit   :fn \"f\" :caller \"g\"}             <-- f (g)
   {:kind :skip   :fn \"g\" :value \"skipped pass g...\"} skipped pass g...

   `standard` is a `pipeline` of parts that also work on their own:
   `note-passed`, `limited` (when given limits), `render` and `indented`. Build your own
   from them, `without`, `only` and `each`."
  (:require [bucket.core.type :as type]
            [bucket.log.entry :as entry]
            [bucket.log.filter :as filter]
            [bucket.log.limit :as limit]
            [bucket.log.protocol :as protocol]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [util.defaults :as default]
            [util.opts :as opts]))

;;; putting parts together

(defn pipeline
  "One log function from `parts` (log functions), run left to right."
  [& parts]
  (fn [logs]
    (reduce (fn [shown part] (part shown)) (vec logs) parts)))

(defn each
  "A log function from `f`, a function of one entry returning the entry to
   print, or nil to leave it out."
  [f]
  (fn [logs]
    (into [] (keep f) logs)))

;;; choosing entries

(def kinds
  "The kinds of recorded entries."
  [:enter :args :output :return :exit :skip])

(defn without
  "A log function leaving out the entries of `kinds`: (without :args :return)."
  [& left-out]
  (doseq [kind left-out]
    (opts/check-choice! "log/without" :kind kinds kind))
  (let [left-out? (set left-out)]
    (each (fn [entry]
            (when-not (left-out? (:kind entry)) entry)))))

(defn only
  "A log function keeping the entries that meet every criterion, as
   bucket.log/filter takes them: (only :level [:gte :warning])."
  [& args]
  (let [criteria (opts/keyword-args "log/only" args)]
    (filter/check-criteria! "log/only" criteria)
    (fn [logs]
      (filter/keep-matching logs criteria))))

;;; the returning: line

(def passing-note
  "What a returning: line shows when the call only hands up what its last
   nested traced call returned."
  "(passing previous result)")

(def note-passed
  "A log function showing `passing-note` in place of the value of every
   returning: entry whose call only handed up what its last nested call
   returned (:passed?), since that value is shown just above."
  (each (fn [entry]
          (if (and (= :return (:kind entry)) (:passed? entry))
            (assoc entry :note passing-note)
            entry))))

;;; size limits

(def limited-kinds
  "The kinds whose values `limited` cuts down."
  [:args :return])

(defn limited
  "A log function cutting the values of args: and returning: lines, or only
   those of `kind` (:args or :return), down to `limits` (see bucket.log.limit:
   a map overriding some limits, or false for none), on top of any given
   before."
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
  "The line for a value whose rendering, or view, threw: its label, then
   <could not be logged: ExceptionInfo>."
  [label class-name]
  (str label "<could not be logged: " class-name ">"))

(defn- value-line
  "`label` and the entry's value pretty-printed within `*limits*` and the
   entry's own :limits, continuation lines aligned after the label."
  [label {:keys [value limits]}]
  (let [[text failure] (type/attempt (fn [] (limit/render value
                                                          (limit/layer (limit/resolve-limits) limits)
                                                          identity
                                                          pretty-text)))]
    (if failure
      (unloggable label (-> failure class .getSimpleName))
      (str label (align-under-label label text)))))

(defn- labeled-line
  "The args: or returning: line under `label`: its note, or that the value
   couldn't be recorded (:unloggable, the exception's class), or its value."
  [label {:keys [note] :as entry}]
  (cond
    note                (str label note)
    (:unloggable entry) (unloggable label (:unloggable entry))
    :else               (value-line label entry)))

(defn line
  "The text printed for `entry`: its recorded data as a line, or its message
   as it is."
  [{:keys [kind caller threw? value] :as entry}]
  (case kind
    :enter  (str "--> " (:fn entry))
    :exit   (entry/exit-message (:fn entry) caller threw?)
    :args   (labeled-line args-label entry)
    :return (labeled-line return-label entry)
    value))

(def render
  "A log function turning every entry's message into the text printed (see
   `line`). Run it once, after the parts that look at the recorded data."
  (each (fn [entry]
          (assoc entry :value (line entry)))))

(defn indented
  "A log function giving each entry its indent in text lines: `spacing`
   spaces per nesting level (:depth)."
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
  "Validate standard's options: known keys, a boolean :note-passed?, a
   non-negative :spacing, and :limits as limits or limits per kind. Returns
   `options`."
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
  "The standard log function: `note-passed` (unless :note-passed? is false),
   `limited` to :limits when given (limits for both lines, or
   {:args {...} :return {...}}), `render`, then `indented` by :spacing
   (default 4)."
  [& args]
  (let [{:keys [limits note-passed? spacing] :or {note-passed? true spacing default/spacing} :as options}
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
  "`sink` (a log vector or a bucket, see bucket.log.protocol) with its logs as
   `log-fn` shows them (`default-log-fn` when nil)."
  [log-fn sink]
  (let [show (or log-fn default-log-fn)]
    (->> sink
         protocol/-current-logs
         vec
         show
         (protocol/-with-logs sink))))
