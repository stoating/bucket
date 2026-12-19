(ns bucket.log.entry
  "Creating log entries and appending them to a log sink (a log vector or a
   bucket, see `logs-of`). bucket.log is the public front door."
  (:require [bucket.log.secret :as secret]
            [clojure.string :as str]
            [bucket.opts :as opts])
  (:import [java.time Instant]))

(def ^:dynamic *depth*
  "Nesting level for an empty log vector; wrap and fill bind it so nested calls start at the caller's depth."
  0)

(def ^:dynamic *caller*
  "The traced function running now, or nil; a <-- line names it as where control returns."
  nil)

(defn exit-message
  "The <-- line for leaving `fname`: <-- f, <-- f (caller), <-- f (caller, threw)."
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
  "Nesting level for the next entry of `logs`: the last entry's, one deeper after a --> line."
  [logs]
  (let [last-entry (peek logs)]
    (cond
      (nil? last-entry) *depth*
      (opens-call? last-entry) (inc (:depth last-entry 0))
      :else (:depth last-entry 0))))

(defn call-marker
  "The :call of a traced call's first or last entry, {:event :fn :error}, read by bucket.export.span."
  ([event fname]
   {:event event :fn fname})
  ([event fname error]
   (cond-> (call-marker event fname)
     error (assoc :error error))))

(def option-keys
  "The options bucket.log/log takes after the message."
  #{:level :depth :check-secrets? :call})

(def recorded-keys
  "Keys an entry recorded by wrap, fill or a skip holds besides its message."
  [:kind :fn :passed? :unloggable :caller :threw?])

(defn- set-keys
  "The entries of map `m` for `ks` whose values are set: not nil or false."
  [m ks]
  (->> (select-keys m ks)
       (filter val)
       (into {})))

(defn- hide-revealed
  "`value` with the revealed secrets hidden, when it is a string."
  [value]
  (if (and (string? value) (seq secret/*revealed*))
    (secret/scrub value)
    value))

(defn make
  "A log entry for message `value` (:level, :depth), revealed secrets
   hidden: {:depth :time :level :value}. Unknown options throw."
  [value & args]
  (let [{:keys [level depth] :as options} (opts/keyword-args "log-entry/make" args)]
    (opts/check! "log-entry/make" #{:level :depth} (or options {}))
    {:depth (or depth 0)
     :time (inst-ms (Instant/now))
     :level (or level :info)
     :value (hide-revealed value)}))

(defn logs-of
  "The log entries of `sink` as a vector: a log vector, a bucket, or nil."
  [sink]
  (let [logs (if (map? sink) (:logs sink) sink)]
    (if (sequential? logs) (vec logs) [])))

(defn with-logs
  "`sink` holding `logs`: a bucket with its :logs replaced, else the logs."
  [sink logs]
  (if (map? sink)
    (assoc sink :logs logs)
    logs))

(defn append
  "`sink` with an entry built from `opts` (:value, :level, :depth, :call,
   :check-secrets? and the `recorded-keys` that are set) appended."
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
