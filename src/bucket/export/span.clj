(ns bucket.export.span
  "A bucket's traced calls as spans. The --> and <-- entries of wrap and fill
   carry a :call marker (see bucket.log.entry/call-marker); walking the logs
   in order with a stack of open calls rebuilds the call tree.

   A bucket is one trace: its root span covers all its logs, each traced
   call is a child span of the call it was made in, and every other entry
   belongs to the innermost call open when it was logged (or the root).

   Ids follow OpenTelemetry: the trace id is 16 bytes (the bucket's ULID is
   16 bytes, so it is used as it is), a span id 8 bytes, both as lowercase
   hex. Span ids are derived from the trace id and the entry's position, so
   exporting the same bucket twice gives the same ids."
  (:import [java.security MessageDigest]))

;;; ids

(def ^:private crockford
  "The ULID alphabet (Crockford's base 32), lowercase."
  "0123456789abcdefghjkmnpqrstvwxyz")

(defn- ulid?
  "Is `id` a ULID: 26 characters of Crockford's base 32?"
  [id]
  (and (string? id)
       (= 26 (count id))
       (every? (fn [ch] (<= 0 (.indexOf crockford (str ch))))
               (.toLowerCase ^String id))))

(defn- ulid-hex
  "The 128 bits of ULID `id` as 32 hex digits."
  [id]
  (->> (.toLowerCase ^String id)
       (reduce (fn [total ch] (+' (*' total 32) (.indexOf crockford (str ch)))) 0)
       biginteger
       (format "%032x")))

(defn- digest-hex
  "The first `size` bytes of the SHA-256 of `text`, as hex."
  [size text]
  (let [digest (-> (MessageDigest/getInstance "SHA-256")
                   (.digest (.getBytes ^String text "UTF-8")))]
    (->> digest
         (take size)
         (map (fn [b] (format "%02x" (bit-and b 0xff))))
         (apply str))))

(defn trace-id
  "The trace id of the bucket with id `bucket-id`: its ULID as hex, or a hash
   of the id when it isn't a ULID."
  [bucket-id]
  (if (ulid? bucket-id)
    (ulid-hex bucket-id)
    (digest-hex 16 (str bucket-id))))

(defn span-id
  "The span id for position `place` (an entry index, or :root) in the trace
   `trace-id`."
  [trace-id place]
  (digest-hex 8 (str trace-id "/" place)))

;;; walking the logs

(defn- millis
  "An entry's time as epoch millis (entries hold millis; an Instant also
   works)."
  [time]
  (if (instance? java.time.Instant time) (inst-ms time) time))

(defn- event-of
  "Which end of a call `entry` marks: :enter, :exit, or nil."
  [entry]
  (get-in entry [:call :event]))

(defn- open-call-named?
  "Is a call to the function named `fname` open?"
  [{:keys [stack spans]} fname]
  (some (fn [id] (= fname (get-in spans [id :name]))) stack))

(defn- current-span
  "The id of the innermost open call, or the root's."
  [{:keys [stack root-id]}]
  (or (peek stack) root-id))

(defn- owned-by
  "`state` with entry ownership recorded: the entry belongs to span `id`."
  [state id]
  (update state :owners conj id))

(defn- enter
  "Open a call: a span named after the function, child of the current one."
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
  [state time error]
  (let [id (peek (:stack state))]
    (-> state
        (update-in [:spans id] assoc :end time :error error)
        (update :stack pop))))

(defn- exit
  "Close the call `entry` ends. Calls opened inside it that never logged
   their own <-- are closed with it."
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
  [state time]
  (if (empty? (:stack state))
    state
    (recur (close-top state time nil) time)))

(defn walk
  "The spans of a bucket, from its id, name and logs:

   {:trace-id \"…\"
    :root     {:span-id :name :start :end :events}  ; the bucket itself
    :calls    [{:span-id :parent-id :name :start :end :events :error} …]
    :owners   [span-id …]}                         ; for each log entry, its span

   Times are epoch millis; :error is the description of a failed call, or
   nil. `now` (millis) is used for a bucket without logs."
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
