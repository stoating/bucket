(ns bucket.log
  "Logging helpers: append log entries to a log vector or a bucket, filter
   them, and print them.

   Log entry format: {:depth int :time long :level keyword :value string}
   - :depth        nesting level (a non-negative integer): a traced call's
                   body is one level deeper than its --> line. Printing
                   indents each level by :spacing spaces (default 4)
   - :time         creation time, epoch milliseconds
   - :level        one of :debug :info :warning :error :critical
   - :value        the message
   - :bucket       (optional) id of the bucket the entry came from, set when
                   entries move into a different bucket (see bucket.core.type/tag)"
  (:refer-clojure :exclude [filter print])
  (:require [bucket.export :as export]
            [bucket.log.entry :as entry]
            [bucket.log.filter :as filter]
            [bucket.log.print :as print]
            [bucket.log.protocol :as protocol]
            [util.opts :as opts]
            [util.defaults :as default]
            [util.output :as output]))

(defn check-spacing!
  "Throw unless `spacing` (spaces per nesting level) is a non-negative
   integer."
  [fn-name spacing]
  (when-not (nat-int? spacing)
    (throw (ex-info (str fn-name ": :spacing must be a non-negative integer (spaces per nesting level)")
                    {:option :spacing})))
  spacing)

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
   - spacing: spaces per nesting level (:depth) in :text lines (default 4,
     util.defaults/spacing)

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
  [sink & args]
  (let [{:keys [out format spacing] :or {out :both format :text spacing default/spacing} :as options}
        (opts/keyword-args "log/print" args)]
    (output/check-options! "log/print" #{:format :spacing} options)
    (export/check-format! "log/print" format :text)
    (check-spacing! "log/print" spacing)
    (output/emit! out
                  (fn [] (print/->stdout sink format spacing))
                  (fn [] (apply print/->file sink :format format :spacing spacing (output/file-args options))))))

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

   Accepts a log vector or a Bucket (or anything satisfying `LogSink`) and
   returns the same kind. With no criteria every entry is kept. Unknown
   criteria, comparisons and levels throw."
  [sink & args]
  (let [criteria (opts/keyword-args "log/filter" args)]
    (opts/check! "log/filter" (set (keys filter/criteria)) criteria)
    (doseq [[criterion spec] criteria]
      (filter/check-criterion! "log/filter" criterion spec))
    (->> (filter/keep-matching (protocol/-current-logs sink) criteria)
         (protocol/-with-logs sink))))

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
   - :check-secrets?  replace the whole message with \"* log redacted *\" when
                   it looks password-like (see bucket.log.secret/likely-secret?)
                   (default false)
   - :call         marks the entry as the start or end of a traced call
                   (see bucket.log.entry/call-marker); wrap and fill set it

   Examples:
     (log logs \"Hello\")
     (log logs \"Hello\" :level :warning :depth 2)
     (log logs \"password123\" :check-secrets? true)

   Unknown options throw.
   Returns: the sink (vector or Bucket) with the new entry appended"
  [sink message & args]
  (let [options (opts/keyword-args "log/log" args)]
    (opts/check! "log/log" entry/option-keys options)
    (entry/append sink (assoc options :value message))))

(defn- log-at
  "Append `message` to `sink` at `level`, for the level helpers (debug, info,
   ...), which take every option of `log` but :level."
  [level fn-name sink message args]
  (let [options (opts/keyword-args fn-name args)]
    (opts/check! fn-name (disj entry/option-keys :level) options)
    (entry/append sink (assoc options :value message :level level))))

(defn debug
  "Add a :debug entry to a vector or bucket sink. Takes the options of `log`
   except :level."
  [sink message & args]
  (log-at :debug "log/debug" sink message args))

(defn info
  "Add an :info entry to a vector or bucket sink. Takes the options of `log`
   except :level."
  [sink message & args]
  (log-at :info "log/info" sink message args))

(defn warning
  "Add a :warning entry to a vector or bucket sink. Takes the options of `log`
   except :level."
  [sink message & args]
  (log-at :warning "log/warning" sink message args))

(defn error
  "Add an :error entry to a vector or bucket sink. Takes the options of `log`
   except :level."
  [sink message & args]
  (log-at :error "log/error" sink message args))

(defn critical
  "Add a :critical entry to a vector or bucket sink. Takes the options of `log`
   except :level."
  [sink message & args]
  (log-at :critical "log/critical" sink message args))
