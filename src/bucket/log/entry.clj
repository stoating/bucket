(ns bucket.log.entry
  "Creating log entries and appending them to a log sink (a log vector or a
   bucket, see `logs-of`). bucket.log is the public front door."
  (:require [bucket.types :refer [CallMarker Level LogEntry LogSink Logs keyword-options]]
            [bucket.util.entries :as entries]
            [bucket.log.secret :as secret]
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
  {:malli/schema [:=> [:cat :string [:maybe :string] :any] :string]}
  [fname caller threw?]
  (let [notes (cond-> []
                caller (conj caller)
                threw? (conj "threw"))]
    (cond-> (str "<-- " fname)
      (seq notes) (str " (" (str/join ", " notes) ")"))))

(defn- opens-call?
  "Is `entry` the --> line of a traced call (its :call marker is :enter)?"
  {:malli/schema [:=> [:cat LogEntry] :boolean]}
  [entry]
  (= :enter (get-in entry [:call :event])))

(defn next-depth
  "Nesting level for the next entry of `logs`: the last entry's, one deeper after a --> line."
  {:malli/schema [:=> [:cat Logs] nat-int?]}
  [logs]
  (let [last-entry (peek logs)]
    (cond
      (nil? last-entry) *depth*
      (opens-call? last-entry) (inc (:depth last-entry 0))
      :else (:depth last-entry 0))))

(defn call-marker
  "The :call of a traced call's first or last entry, {:event :fn :error}, read by bucket.export.span."
  {:malli/schema [:function
                 [:=> [:cat [:enum :enter :exit] :string] CallMarker]
                 [:=> [:cat [:enum :enter :exit] :string [:maybe :string]] CallMarker]]}
  ([event fname]
   {:event event :fn fname})
  ([event fname error]
   (cond-> (call-marker event fname)
     error (assoc :error error))))

(def option-keys
  "The options bucket.log/log takes after the message."
  #{:level :depth :check-secrets? :call})

(defn check-options!
  "Throw unless the values of bucket.log/log's `options` are valid: a known
   :level, a whole-number :depth, :check-secrets? true, false or :lenient."
  {:malli/schema [:=> [:cat :string :map] :map]}
  [fn-name options]
  (when (contains? options :level)
    (opts/check-choice! fn-name :level [:debug :info :warning :error :critical] (:level options)))
  (when (and (contains? options :depth) (not (nat-int? (:depth options))))
    (throw (ex-info (str fn-name ": :depth must be a whole number, got " (opts/shown-value (:depth options)))
                    {:fn fn-name :option :depth :value (opts/shown-value (:depth options))})))
  (when (contains? options :check-secrets?)
    (opts/check-choice! fn-name :check-secrets? [true false :lenient] (:check-secrets? options)))
  options)

(def recorded-keys
  "Keys an entry recorded by wrap, fill or a skip holds besides its message."
  [:kind :fn :passed? :unloggable :caller :threw?])

(defn- set-keys
  "The entries of map `m` for `ks` whose values are set: not nil or false."
  {:malli/schema [:=> [:cat :map [:sequential :keyword]] :map]}
  [m ks]
  (->> (select-keys m ks)
       (filter val)
       (into {})))

(defn- hide-revealed
  "`value` with the revealed secrets hidden, when it is a string."
  {:malli/schema [:=> [:cat :any] :any]}
  [value]
  (if (and (string? value) (seq secret/*revealed*))
    (secret/scrub value)
    value))

(defn make
  "A log entry for message `value` (:level, :depth), revealed secrets
   hidden: {:depth :time :level :value}. Unknown options throw."
  {:malli/schema [:=> [:cat :any (keyword-options [:map
                                                [:level {:optional true} [:maybe Level]]
                                                [:depth {:optional true} [:maybe nat-int?]]])]
                  LogEntry]}
  [value & args]
  (let [{:keys [level depth] :as options} (opts/keyword-args "log-entry/make" args)]
    (opts/check! "log-entry/make" #{:level :depth} (or options {}))
    {:depth (or depth 0)
     :time (inst-ms (Instant/now))
     :level (or level :info)
     :value (hide-revealed value)}))

(defn logs-of
  "The log entries of `sink` as a vector: a log vector, a bucket, or nil."
  {:malli/schema [:=> [:cat LogSink] Logs]}
  [sink]
  (let [logs (entries/of :logs sink)]
    (if (sequential? logs) (vec logs) [])))

(defn append
  "`sink` with an entry built from `opts` (:value, :level, :depth, :call,
   :check-secrets? and the `recorded-keys` that are set) appended. With
   :check-secrets?, a text message that looks secret is replaced whole; in
   data, only what looks secret (bucket.log.secret/redact-checked)."
  {:malli/schema [:=> [:cat LogSink [:map
                                  [:value :any]
                                  [:level {:optional true} [:maybe Level]]
                                  [:depth {:optional true} [:maybe nat-int?]]
                                  [:check-secrets? {:optional true} [:maybe [:or :boolean [:= :lenient]]]]
                                  [:call {:optional true} [:maybe CallMarker]]]]
                  LogSink]}
  [sink {:keys [value level depth check-secrets? call] :as options}]
  (let [logs (logs-of sink)
        actual-depth (or depth (next-depth logs))
        strictness (if (= :lenient check-secrets?) :lenient :strict)
        actual-message (cond
                         (not check-secrets?) value
                         (not (string? value)) (secret/redact-checked value strictness)
                         (secret/likely-secret? value strictness) "* log redacted *"
                         :else value)
        base-entry (merge (make actual-message
                                :level (or level :info)
                                :depth actual-depth)
                          (set-keys options recorded-keys))
        entry (cond-> base-entry
                call (assoc :call (cond-> call
                                    (:error call) (update :error hide-revealed))))
        updated-logs (conj logs entry)]
    (entries/with :logs sink updated-logs)))
