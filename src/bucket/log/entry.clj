(ns bucket.log.entry
  "Creating log entries and appending them to a log sink (a log vector or a
   bucket, see `logs-of`). bucket.log is the public front door."
  (:require [bucket.log.secret :as secret]
            [clojure.string :as str]
            [bucket.opts :as opts])
  (:import [java.time Instant]))

(def ^:dynamic *depth*
  "Nesting level used when a log vector is empty. wrap and fill bind this while a
   wrapped action runs, so nested wrapped calls and logs written from inside an
   action start at the caller's depth instead of at 0."
  0)

(def ^:dynamic *caller*
  "Name of the wrapped or traced function currently running; nil
   outside one. `log-function` and traced calls bind it while their function runs,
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

(defn- opens-call?
  "Is `entry` the --> line of a traced call (its :call marker is :enter)?"
  [entry]
  (= :enter (get-in entry [:call :event])))

(defn next-depth
  "Nesting level for the next entry appended to `logs`: the last entry's
   :depth, one deeper when that entry opened a traced call (what follows a
   --> line is the call's body); `*depth*` for an empty vector."
  [logs]
  (let [last-entry (peek logs)]
    (cond
      (nil? last-entry) *depth*
      (opens-call? last-entry) (inc (:depth last-entry 0))
      :else (:depth last-entry 0))))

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
  #{:level :depth :check-secrets? :call})

(def recorded-keys
  "What an entry recorded by wrap, fill or a skipped step holds besides its
   message (see bucket.log): :kind and :fn, and for some kinds :passed?,
   :unloggable, :caller and :threw?."
  [:kind :fn :passed? :unloggable :caller :threw?])

(defn- set-keys
  "The entries of map `m` for `ks` whose values are set: not nil or false."
  [m ks]
  (->> (select-keys m ks)
       (filter val)
       (into {})))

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
   - :depth - nesting level (default 0); printing indents it by
     bucket.util.defaults/spacing spaces per level

   Examples:
     (make \"Hello\")
     (make \"Hello\" :level :warning :depth 2)

   A string value has any revealed secrets hidden (see
   bucket.log.secret/*revealed*). Unknown options throw.

   Returns: {:depth int :time Long :level keyword :value string}"
  [value & args]
  (let [{:keys [level depth] :as options} (opts/keyword-args "log-entry/make" args)]
    (opts/check! "log-entry/make" #{:level :depth} (or options {}))
    {:depth (or depth 0)
     :time (inst-ms (Instant/now))
     :level (or level :info)
     :value (hide-revealed value)}))

(defn logs-of
  "The log entries of `sink` as a vector: a log vector or seq, a bucket (any
   map with :logs), or nil."
  [sink]
  (let [logs (if (map? sink) (:logs sink) sink)]
    (if (sequential? logs) (vec logs) [])))

(defn with-logs
  "`sink` holding `logs`: a bucket (any map) with its :logs replaced, else
   the logs themselves."
  [sink logs]
  (if (map? sink)
    (assoc sink :logs logs)
    logs))

(defn append
  "Append a log entry built from `opts` to `sink` and return the sink.

   Options: :value, :level (default :info), :depth (default `next-depth`),
   :check-secrets? (replace the message with
   \"* log redacted *\" when it looks password-like), :call (marks the
   entry as the start or end of a traced call, see `call-marker`), and the
   `recorded-keys`, kept when they are set (not nil or false), so an entry
   stays small and prints its keys in order."
  [sink {:keys [value level depth check-secrets? call] :as options}]
  (let [logs (logs-of sink)
        actual-depth (or depth (next-depth logs))
        actual-message (if (and check-secrets? (secret/likely-secret? value))
                         "* log redacted *"
                         value)
        base-entry (merge (make actual-message
                                :level (or level :info)
                                :depth actual-depth)
                          (set-keys options recorded-keys))
        entry (cond-> base-entry
                call (assoc :call (cond-> call
                                    (:error call) (update :error hide-revealed))))
        updated-logs (conj logs entry)]
    (with-logs sink updated-logs)))
