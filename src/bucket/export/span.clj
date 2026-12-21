(ns bucket.export.span
  "A bucket's traced calls as spans, rebuilt from the :call markers of the
   --> and <-- entries. A bucket is one trace; span ids derive from the
   trace id and the entry's position, so exporting twice gives the same ids."
  (:import [java.security MessageDigest])
  (:require [bucket.types :refer [Id LogEntry SpanWalk SpanWalkState Time]]
            [bucket.util.format :as format]))

(def ^:private crockford
  "The ULID alphabet (Crockford's base 32), lowercase."
  "0123456789abcdefghjkmnpqrstvwxyz")

(defn- ulid?
  "Is `id` a ULID: 26 characters of Crockford's base 32?"
  {:malli/schema [:=> [:cat :any] :boolean]}
  [id]
  (and (string? id)
       (= 26 (count id))
       (every? (fn [ch] (<= 0 (.indexOf crockford (str ch))))
               (.toLowerCase ^String id))))

(defn- ulid-hex
  "The 128 bits of ULID `id` as 32 hex digits."
  {:malli/schema [:=> [:cat :string] :string]}
  [id]
  (->> (.toLowerCase ^String id)
       (reduce (fn [total ch] (+' (*' total 32) (.indexOf crockford (str ch)))) 0)
       biginteger
       (format "%032x")))

(defn- digest-hex
  "The first `size` bytes of the SHA-256 of `text`, as hex."
  {:malli/schema [:=> [:cat pos-int? :string] :string]}
  [size text]
  (let [digest (-> (MessageDigest/getInstance "SHA-256")
                   (.digest (.getBytes ^String text "UTF-8")))]
    (->> digest
         (take size)
         (map (fn [b] (format "%02x" (bit-and b 0xff))))
         (apply str))))

(defn trace-id
  "The trace id of a bucket: its ULID as hex, or a hash of a non-ULID id."
  {:malli/schema [:=> [:cat Id] :string]}
  [bucket-id]
  (if (ulid? bucket-id)
    (ulid-hex bucket-id)
    (digest-hex 16 (str bucket-id))))

(defn span-id
  "The span id for position `place` (an entry index, or :root) in trace `trace-id`."
  {:malli/schema [:=> [:cat :string :any] :string]}
  [trace-id place]
  (digest-hex 8 (str trace-id "/" place)))

(defn- millis
  "An entry's time as epoch millis."
  {:malli/schema [:=> [:cat Time] :int]}
  [time]
  (format/time->millis time))

(defn- event-of
  "Which end of a call `entry` marks: :enter, :exit, or nil."
  {:malli/schema [:=> [:cat LogEntry] [:maybe [:enum :enter :exit]]]}
  [entry]
  (get-in entry [:call :event]))

(defn- open-call-named?
  "Is a call to the function named `fname` open?"
  {:malli/schema [:=> [:cat SpanWalkState [:maybe :string]] [:maybe :boolean]]}
  [{:keys [stack spans]} fname]
  (some (fn [id] (= fname (get-in spans [id :name]))) stack))

(defn- current-span
  "The id of the innermost open call, or the root's."
  {:malli/schema [:=> [:cat SpanWalkState] :string]}
  [{:keys [stack root-id]}]
  (or (peek stack) root-id))

(defn- owned-by
  "`state` with entry ownership recorded: the entry belongs to span `id`."
  {:malli/schema [:=> [:cat SpanWalkState :string] SpanWalkState]}
  [state id]
  (update state :owners conj id))

(defn- enter
  "Open a call: a span named after the function, child of the current one."
  {:malli/schema [:=> [:cat SpanWalkState :string LogEntry] SpanWalkState]}
  [state id entry]
  (let [span {:span-id id
              :parent-id (current-span state)
              :name (get-in entry [:call :fn])
              :start (millis (:time entry))
              :events []}]
    (-> state
        (update :spans assoc id span)
        (update :order conj id)
        (update :stack conj id)
        (owned-by id))))

(defn- close-top
  "Close the innermost open call at `time`, with `error` (or nil)."
  {:malli/schema [:=> [:cat SpanWalkState Time [:maybe :string]] SpanWalkState]}
  [state time error]
  (let [id (peek (:stack state))]
    (-> state
        (update-in [:spans id] assoc :end time :error error)
        (update :stack pop))))

(defn- exit
  "Close the call `entry` ends, and the calls opened inside it that never logged a <--."
  {:malli/schema [:=> [:cat SpanWalkState LogEntry] SpanWalkState]}
  [state entry]
  (let [fname (get-in entry [:call :fn])
        time (millis (:time entry))
        unclosed (->> (:stack state)
                      reverse
                      (take-while (fn [id] (not= fname (get-in state [:spans id :name]))))
                      count)
        inner-closed (nth (iterate (fn [s] (close-top s time nil)) state) unclosed)
        id (peek (:stack inner-closed))]
    (-> inner-closed
        (close-top time (get-in entry [:call :error]))
        (owned-by id))))

(defn- add-event
  "Record `entry` as an event of the current span."
  {:malli/schema [:=> [:cat SpanWalkState LogEntry] SpanWalkState]}
  [state entry]
  (let [id (current-span state)
        event {:time (millis (:time entry)) :level (:level entry) :message (:value entry)}]
    (if (= id (:root-id state))
      (-> state
          (update :root-events conj event)
          (owned-by id))
      (-> state
          (update-in [:spans id :events] conj event)
          (owned-by id)))))

(defn- next-state
  "The walk after entry number `index`."
  {:malli/schema [:=> [:cat :string SpanWalkState [:tuple nat-int? LogEntry]] SpanWalkState]}
  [trace-id state [index entry]]
  (cond
    (= :enter (event-of entry))
    (enter state (span-id trace-id index) entry)

    (and (= :exit (event-of entry))
         (open-call-named? state (get-in entry [:call :fn])))
    (exit state entry)

    :else
    (add-event state entry)))

(defn- close-all
  "Close the calls still open at the end of the logs, at `time`."
  {:malli/schema [:=> [:cat SpanWalkState Time] SpanWalkState]}
  [state time]
  (if (empty? (:stack state))
    state
    (recur (close-top state time nil) time)))

(defn walk
  "The spans of a bucket: {:trace-id :root :calls :owners}, :owners naming
   each log entry's span. `now` stands in for the times of a bucket without logs."
  {:malli/schema [:=> [:cat Id [:maybe :string] [:sequential LogEntry] :int] SpanWalk]}
  [bucket-id bucket-name logs now]
  (let [trace (trace-id bucket-id)
        root-id (span-id trace :root)
        times (map (comp millis :time) logs)
        start (if (seq times) (apply min times) now)
        end (if (seq times) (apply max times) now)
        walked (->> logs
                    (map-indexed vector)
                    (reduce (partial next-state trace)
                            {:root-id root-id :stack [] :spans {} :order [] :owners [] :root-events []}))
        closed (close-all walked end)]
    {:trace-id trace
     :root {:span-id root-id
            :name (or bucket-name "bucket")
            :start start
            :end end
            :events (:root-events closed)}
     :calls (mapv (:spans closed) (:order closed))
     :owners (:owners closed)}))
