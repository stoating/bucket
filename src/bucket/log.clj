(ns bucket.log
  "Logging helpers: append log entries to a log vector or a bucket, filter
   them, choose what is printed of them (log functions), and print them.

   Log entry format: {:depth int :time long :level keyword :value any}
   - :depth        nesting level (a non-negative integer): a traced call's
                   body is one level deeper than its --> line. Text lines
                   indent each level 4 spaces, or by the entry's :indent
                   (`indented`, standard's :spacing)
   - :time         creation time, epoch milliseconds
   - :level        one of :debug :info :warning :error :critical
   - :value        the message: your text, or for a recorded entry its data
   - :kind         (recorded entries) :enter :args :output :return :exit, the
                   calls wrap and fill record, or :skip, a skipped step; with
                   :fn, the function's name (see bucket.wrap.entries)
   - :bucket       (optional) id of the bucket the entry came from, set when
                   entries move into a different bucket (see bucket.core.type/tag)

   Several buckets' logs combine into one with `combine` (shared history
   once) or `chronological`: what gather, pour-in, bucketize and wrap take as
   :logs-fn.

   A log function takes the entries and returns those to print, as printed:
   spill and `print` run one, `standard` unless given another. Build your
   own from `pipeline` and the parts `note-passed`, `limited`, `render`,
   `indented`, `without`, `only` and `each` (see bucket.log.shape.parts)."
  (:refer-clojure :exclude [filter print])
  (:require [bucket.types :refer [FilterCriteria Level LevelLogOptions LimitsOverride LogEntry LogFn LogOptions LogPrintOptions LogSink LogStandardOptions Logs RecordedKind keyword-options]]
            [bucket.export :as export]
            [bucket.log.combine :as combine]
            [bucket.log.entry :as entry]
            [bucket.log.filter :as filter]
            [bucket.log.line :as line]
            [bucket.log.print :as print]
            [bucket.log.shape :as shape]
            [bucket.log.shape.parts :as shape-parts]
            [bucket.util.entries :as entries]
            [bucket.opts :as opts]
            [bucket.util.output :as output]))

(defn print
  "Print log entries according to output mode.

   Args:
   - sink: log vector or Bucket
   - out: output mode - :none, :stdout, :file, or :both (default :both)
   - dir: optional output directory for :file or :both modes (default: ./logs)
   - name: optional base filename (without extension) for :file or :both modes
   - timestamp?: boolean, whether to prepend timestamp to filename (default: true)
   - format: :text (default) one formatted line per entry | :json-lines |
     :ecs | :otel, the structured formats of bucket.export (files get the
     .jsonl extension)
   - log-fn: the log function the entries pass through first (default
     `standard`: (standard), which also sets the indent of :text lines);
     in every format

   Output modes:
   - :none   - Don't output logs anywhere
   - :stdout - Print logs to stdout only
   - :file   - Write logs to .log file only
   - :both   - Print to stdout AND write to .log file

   Filename generation:
   - If both name and timestamp?: <timestamp>-<n>.log
   - If only timestamp?: <timestamp>.log
   - If only name: <n>.log
   - If neither: logs.log

   Each log entry is printed with appropriate formatting.

   Unknown options and an invalid :out throw."
  {:malli/schema [:=> [:cat LogSink (keyword-options LogPrintOptions)] LogSink]}
  [sink & args]
  (let [{:keys [format log-fn] :or {format :text} :as options}
        (opts/keyword-args "log/print" args)]
    (output/check-options! "log/print" #{:format :log-fn} options)
    (export/check-format! "log/print" format :text)
    (some->> log-fn (opts/check-fn! "log/print" :log-fn "the log entries"))
    (let [shown (shape/shown log-fn sink)]
      (output/print-part! (print/text shown format) options (print/naming shown (:name options) format))
      sink)))

(defn filter
  "Keep the log entries that meet every criterion given; the rest are
   dropped. Each criterion is [comparison target]:

   - :level   [:lte | :gte | :eq  level]   in the order :debug < :info <
                                           :warning < :error < :critical
   - :depth  [:lte | :gte | :eq  n]       entries without :depth count as 0
   - :time    [:lte | :gte | :eq  t]       t an Instant or epoch millis;
                                           entries without a time are dropped
   - :value   [:eq | :neq  regex]          the message matches (:eq) or
                                           doesn't (:neq); a string is turned
                                           into a regex

   ```clojure
   (log/filter sink :level [:gte :warning])
   (log/filter sink :level [:gte :info] :value [:neq #\"heartbeat\"])
   ```

   Accepts a log vector or a Bucket  and
   returns the same kind. With no criteria every entry is kept. Unknown
   criteria, comparisons and levels throw."
  {:malli/schema [:=> [:cat LogSink (keyword-options FilterCriteria)] LogSink]}
  [sink & args]
  (let [criteria (opts/keyword-args "log/filter" args)]
    (filter/check-criteria! "log/filter" criteria)
    (->> (filter/keep-matching (entry/logs-of sink) criteria)
         (entries/with :logs sink))))

(defn combine
  "Every log vector's entries, in order; history the buckets share (the
   longest run of the same entries at the start of two of them, as when
   buckets come from one parent) once, where it first appears. The :logs-fn
   gather, pour-in, bucketize and wrap use by default.

   ```clojure
   (b/gather buckets :logs-fn (fn [& logs] (log/filter (apply log/combine logs) :level [:gte :warning])))
   ```"
  {:malli/schema [:=> [:cat [:* [:sequential LogEntry]]] Logs]}
  [& log-vectors]
  (apply combine/combine log-vectors))

(defn chronological
  "`combine`, then sorted by :time: (b/gather buckets :logs-fn log/chronological)."
  {:malli/schema [:=> [:cat [:* [:sequential LogEntry]]] Logs]}
  [& log-vectors]
  (apply combine/chronological log-vectors))

(defn log
  "Add a log entry with `message` to a sink and return the sink.

   The sink is a log vector, or a Bucket map (or any map with a :logs
   vector). The message always comes second; options follow it in pairs.

   Options:
   - :level        log level keyword (default :info)
   - :depth        nesting level (default: the last entry's :depth, one
                   deeper when it is the --> line of a traced call; for no
                   entries bucket.log.entry/*depth*, which is 0
                   outside wrap)
   - :check-secrets?  replace a text message with \"* log redacted *\" when
                   it looks password-like (see bucket.log.secret/likely-secret?);
                   in a data message, only what looks secret becomes <redacted>,
                   keys kept (bucket.log.secret/redact-checked):
                   true: strictly, parts of words count (\"compass\") |
                   :lenient: whole secret words only (\"password\", \"api key\") |
                   false (default)
   - :call         marks the entry as the start or end of a traced call
                   (see bucket.log.entry/call-marker); wrap and fill set it

   Examples:
     (log logs \"Hello\")
     (log logs \"Hello\" :level :warning :depth 2)
     (log logs \"password123\" :check-secrets? true)
     (log logs \"monkey business\" :check-secrets? :lenient)   ; kept

   Unknown options, and invalid :level, :depth or :check-secrets? values, throw.
   Returns: the sink (vector or Bucket) with the new entry appended"
  {:malli/schema [:=> [:cat LogSink :any (keyword-options LogOptions)] LogSink]}
  [sink message & args]
  (let [options (opts/keyword-args "log/log" args)]
    (opts/check! "log/log" entry/option-keys options)
    (entry/check-options! "log/log" options)
    (entry/append sink (assoc options :value message))))

(defn- log-at
  "Append `message` to `sink` at `level`, for debug, info, ..."
  {:malli/schema [:=> [:cat Level :string LogSink :any [:maybe [:sequential :any]]] LogSink]}
  [level fn-name sink message args]
  (let [options (opts/keyword-args fn-name args)]
    (opts/check! fn-name (disj entry/option-keys :level) options)
    (entry/check-options! fn-name options)
    (entry/append sink (assoc options :value message :level level))))

(defn debug
  "Add a :debug entry to a vector or bucket sink. Takes the options of `log`
   except :level."
  {:malli/schema [:=> [:cat LogSink :any (keyword-options LevelLogOptions)] LogSink]}
  [sink message & args]
  (log-at :debug "log/debug" sink message args))

(defn info
  "Add an :info entry to a vector or bucket sink. Takes the options of `log`
   except :level."
  {:malli/schema [:=> [:cat LogSink :any (keyword-options LevelLogOptions)] LogSink]}
  [sink message & args]
  (log-at :info "log/info" sink message args))

(defn warning
  "Add a :warning entry to a vector or bucket sink. Takes the options of `log`
   except :level."
  {:malli/schema [:=> [:cat LogSink :any (keyword-options LevelLogOptions)] LogSink]}
  [sink message & args]
  (log-at :warning "log/warning" sink message args))

(defn error
  "Add an :error entry to a vector or bucket sink. Takes the options of `log`
   except :level."
  {:malli/schema [:=> [:cat LogSink :any (keyword-options LevelLogOptions)] LogSink]}
  [sink message & args]
  (log-at :error "log/error" sink message args))

(defn critical
  "Add a :critical entry to a vector or bucket sink. Takes the options of `log`
   except :level."
  {:malli/schema [:=> [:cat LogSink :any (keyword-options LevelLogOptions)] LogSink]}
  [sink message & args]
  (log-at :critical "log/critical" sink message args))

(defn standard
  "The standard log function, the one spill and `print` run by default:
   `note-passed`, `limited` to :limits when given, `render`, then
   `indented` by :spacing.

   Options:
   - :limits        size limits for the args: and returning: lines (see
                    bucket.log.limit): a map overriding some of :max-items 25,
                    :max-depth 6, :max-string 200, :max-lines 40,
                    :max-chars 4000 (nil turns one off), or false for none;
                    or per line, {:args {...} :return {...}}
   - :note-passed?  show \"returning: (passing previous result)\" when a
                    call only hands up what its last nested traced call
                    returned, shown just above (default true)
   - :spacing       spaces per nesting level in text lines (default 4)
   - :enter-fn      the text of a traced call's --> line, a function of its
                    :enter entry (default `enter-line`: --> f)
   - :exit-fn       the text of its <-- line, a function of its :exit entry
                    (default `exit-line`: <-- f (caller, threw))

   ```clojure
   (spouts/spill b :log-fn (log/standard :limits {:max-lines 8}))
   (log/standard :enter-fn (fn [entry] (str \"> \" (:fn entry))))
   ```"
  {:malli/schema [:=> [:cat (keyword-options LogStandardOptions)] LogFn]}
  [& args]
  (apply shape/standard args))

(defn pipeline
  "One log function from `parts` (log functions), run left to right:
   (pipeline (without :args) note-passed render)."
  {:malli/schema [:=> [:cat [:* LogFn]] LogFn]}
  [& parts]
  (apply entries/pipeline parts))

(defn each
  "A log function from `f`, a function of one entry returning the entry to
   print (changed or not), or nil to leave it out."
  {:malli/schema [:=> [:cat [:=> [:cat LogEntry] [:maybe LogEntry]]] LogFn]}
  [f]
  (entries/each f))

(defn without
  "A log function leaving out the recorded entries of `kinds`: :enter :args
   :output :return :exit :skip. (without :args :return) shows only the calls."
  {:malli/schema [:=> [:cat [:* RecordedKind]] LogFn]}
  [& kinds]
  (apply shape-parts/without kinds))

(defn only
  "A log function keeping the entries that meet every criterion, as `filter`
   takes them: (only :level [:gte :warning]). Put it after `render` to match
   :value against the printed text."
  {:malli/schema [:=> [:cat (keyword-options FilterCriteria)] LogFn]}
  [& criteria]
  (apply shape-parts/only criteria))

(def note-passed
  "A log function showing \"returning: (passing previous result)\" for each
   call that only hands up what its last nested traced call returned."
  shape-parts/note-passed)

(defn limited
  "A log function cutting the values of the args: and returning: lines (or
   only those of `kind`, :args or :return) down to `limits`, as for
   `standard`'s :limits. Put it before `render`."
  {:malli/schema [:function
                 [:=> [:cat LimitsOverride] LogFn]
                 [:=> [:cat [:maybe [:enum :args :return]] LimitsOverride] LogFn]]}
  ([limits] (shape-parts/limited limits))
  ([kind limits] (shape-parts/limited kind limits)))

(def render
  "A log function turning every recorded entry into the text line printed:
   --> f, args: [...], returning: ..., <-- f (caller). Put it after the
   parts that look at the recorded data."
  shape-parts/render)

(def enter-line
  "The standard text of a traced call's --> line, from its :enter entry: --> f.
   standard's :enter-fn replaces it."
  line/enter-line)

(def exit-line
  "The standard text of a traced call's <-- line, from its :exit entry (:fn,
   :caller, :threw?): <-- f, <-- f (caller), <-- f (caller, threw).
   standard's :exit-fn replaces it."
  line/exit-line)

(defn indented
  "A log function giving each entry's text line `spacing` spaces per nesting
   level, as `standard`'s :spacing."
  {:malli/schema [:=> [:cat nat-int?] LogFn]}
  [spacing]
  (shape-parts/indented spacing))
