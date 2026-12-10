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

(def option-keys
  "The options bucket.log/log takes after the message."
  #{:level :indent :indent-next :check-secrets?})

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
     :value (if (and (string? value) (seq secret/*revealed*)) (secret/scrub value) value)}))

(defn append
  "Append a log entry built from `opts` to `sink` and return the sink.

   Options: :value, :level (default :info), :indent (default `next-indent`),
   :indent-next, and :check-secrets? (replace the message with
   \"* log redacted *\" when it looks password-like)."
  [sink {:keys [value level indent check-secrets? indent-next]}]
  (let [logs (protocol/-current-logs sink)
        actual-indent (or indent (next-indent logs))
        actual-message (if (and check-secrets? (secret/likely-secret? value))
                         "* log redacted *"
                         value)
        base-entry (make actual-message
                         :level (or level :info)
                         :indent actual-indent)
        entry (cond-> base-entry
                (some? indent-next) (assoc :indent-next indent-next))
        updated-logs (conj logs entry)]
    (protocol/-with-logs sink updated-logs)))
