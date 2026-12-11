(ns bucket.log.entry
  "Creating log entries and appending them to a log sink (a log vector or a
   bucket, see bucket.log.protocol). bucket.log is the public front door."
  (:require [bucket.log.protocol :as protocol]
            [bucket.log.secret :as secret]
            [clojure.string :as str]
            [util.opts :as opts])
  (:import [java.time Instant]))

(def ^:dynamic *indent*
  "Indent used when a log vector is empty. `log-function` binds this while a
   wrapped action runs, so nested wrapped calls and logs written from inside an
   action start at the caller's depth instead of at 0."
  0)

(def ^:dynamic *caller*
  "Name of the wrapped or funneled function currently running; nil
   outside one. `log-function` and funneled calls bind it while their function runs,
   so a <-- line can name the function control returns to."
  nil)

(defn exit-message
  "The <-- line for leaving function `fname`: `caller` (the function returned
   to, or nil at the top) in parentheses, and whether it `threw?`.

   <-- f            <-- f (caller)
   <-- f (threw)    <-- f (caller, threw)"
  [fname caller threw?]
  (let [notes (cond-> []
                caller (conj caller)
                threw? (conj "threw"))]
    (cond-> (str "<-- " fname)
      (seq notes) (str " (" (str/join ", " notes) ")"))))

(defn next-indent
  "Indent for the next entry appended to `logs`: the last entry's :indent-next
   when present, else its :indent, else `*indent*` for an empty vector."
  [logs]
  (let [last-entry (peek logs)]
    (cond
      (nil? last-entry) *indent*
      (contains? last-entry :indent-next) (:indent-next last-entry)
      :else (:indent last-entry))))

(defn call-marker
  "The :call value of the entry that starts or ends a traced call of the
   function named `fname` (see bucket.wrap and bucket.wrap.trace). Exporters
   read it to rebuild the calls as spans (see bucket.export.span):

   (call-marker :enter \"f\")                         {:event :enter :fn \"f\"}
   (call-marker :exit \"f\")                          {:event :exit :fn \"f\"}
   (call-marker :exit \"f\" \"ExceptionInfo: boom\")  {:event :exit :fn \"f\" :error \"ExceptionInfo: boom\"}"
  ([event fname]
   {:event event :fn fname})
  ([event fname error]
   (cond-> (call-marker event fname)
     error (assoc :error error))))

(def option-keys
  "The options bucket.log/log takes after the message."
  #{:level :indent :indent-next :check-secrets? :call})

(defn- hide-revealed
  "`value` with the currently revealed secrets hidden, when it is a string
   (see bucket.log.secret/*revealed*)."
  [value]
  (if (and (string? value) (seq secret/*revealed*))
    (secret/scrub value)
    value))

(defn make
  "Create a log entry map for the message `value`.

   Options:
   - :level  - one of :debug :info :warning :error :critical (default :info)
   - :indent - indentation level (default 0)

   Examples:
     (make \"Hello\")
     (make \"Hello\" :level :warning :indent 2)

   A string value has any revealed secrets hidden (see
   bucket.log.secret/*revealed*). Unknown options throw.

   Returns: {:indent int :time Long :level keyword :value string}"
  [value & args]
  (let [{:keys [level indent] :as options} (opts/keyword-args "log-entry/make" args)]
    (opts/check! "log-entry/make" #{:level :indent} (or options {}))
    {:indent (or indent 0)
     :time (inst-ms (Instant/now))
     :level (or level :info)
     :value (hide-revealed value)}))

(defn append
  "Append a log entry built from `opts` to `sink` and return the sink.

   Options: :value, :level (default :info), :indent (default `next-indent`),
   :indent-next, :check-secrets? (replace the message with
   \"* log redacted *\" when it looks password-like), and :call (marks the
   entry as the start or end of a traced call, see `call-marker`)."
  [sink {:keys [value level indent check-secrets? indent-next call]}]
  (let [logs (protocol/-current-logs sink)
        actual-indent (or indent (next-indent logs))
        actual-message (if (and check-secrets? (secret/likely-secret? value))
                         "* log redacted *"
                         value)
        base-entry (make actual-message
                         :level (or level :info)
                         :indent actual-indent)
        entry (cond-> base-entry
                (some? indent-next) (assoc :indent-next indent-next)
                call (assoc :call (cond-> call
                                    (:error call) (update :error hide-revealed))))
        updated-logs (conj logs entry)]
    (protocol/-with-logs sink updated-logs)))
