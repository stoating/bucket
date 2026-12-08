(ns bucket.error.entry
  "Error entries. A bucket's :errors is a vector of entries; the bucket has
   failed when the vector is non-empty, whatever the entries contain.

   Every entry is normalized to a map:
   - Throwable  -> {:exception e :message (ex-message e)}
   - string     -> {:message s}
   - map        -> kept as is
   - nil        -> {}  (an error with no details is still an error)
   - other      -> {:data x}
   Entries may also carry :bucket, the id of the bucket the error came from,
   once errors from several buckets have been combined.

   An entry made while secrets are revealed to a function (see
   bucket.log.secret/*revealed*) has them hidden in :message and :data. Its
   exception can't be changed, so the entry keeps the strings to hide, marked
   secret, under ::scrub; `exception-message`, `exception-data` and
   `stacktrace` apply them."
  (:require [bucket.log.secret :as secret]
            [clojure.stacktrace :as st]))

(defn- scrubbed
  "Hide the currently revealed secrets in a new entry."
  [entry]
  (let [revealed secret/*revealed*]
    (if (empty? revealed)
      entry
      (cond-> entry
        (string? (:message entry)) (update :message #(secret/scrub-with revealed %))
        (contains? entry :data) (update :data #(secret/scrub-data revealed %))
        (:exception entry) (assoc ::scrub (secret/mark revealed))))))

(defn make
  "Normalize one error value into an entry map (see namespace doc)."
  [x]
  (scrubbed
   (cond
     (instance? Throwable x) {:exception x :message (ex-message x)}
     (string? x) {:message x}
     (map? x) x
     (nil? x) {}
     :else {:data x})))

(defn printable
  "`entry` ready to be printed whole: when it hides strings (see ::scrub), its
   exception is replaced by a map of class and hidden message, since printing
   the exception itself would show them."
  [entry]
  (if-let [sc (::scrub entry)]
    (cond-> (dissoc entry ::scrub)
      (:exception entry) (assoc :exception {:class (.getName (class (:exception entry)))
                                            :message (secret/scrub-with (if (secret/secret? sc) @sc #{})
                                                                        (ex-message (:exception entry)))}))
    entry))

(defn- scrub-strings [entry]
  (let [sc (::scrub entry)]
    (if (secret/secret? sc) @sc #{})))

(defn scrub-text
  "Text about `entry`'s exception with the entry's hidden strings replaced."
  [entry s]
  (secret/scrub-with (scrub-strings entry) s))

(defn exception-message
  "The message of `t` (the entry's exception or one of its causes), with the
   entry's hidden strings replaced."
  [entry t]
  (scrub-text entry (ex-message t)))

(defn exception-data
  "The ex-data of `t` (the entry's exception or one of its causes), with the
   entry's hidden strings replaced."
  [entry t]
  (secret/scrub-data (scrub-strings entry) (ex-data t)))

(defn normalize
  "Normalize an :errors value into a vector of entries.

   Accepts nil (no errors) or a sequential collection. Anything else is a
   mistake (e.g. a bare exception instead of [exception]) and throws."
  [errors]
  (cond
    (nil? errors) []
    (sequential? errors) (mapv make errors)
    :else (throw (ex-info (str ":errors must be a vector of errors, got " (.getName (class errors))
                               "; wrap a single error in a vector: [x]")
                          {:errors errors}))))

(defn stacktrace
  "Stack trace text for an entry's exception, or nil."
  [{:keys [exception] :as entry}]
  (when exception
    (scrub-text entry (with-out-str (st/print-stack-trace exception)))))

(defn describe
  "One-line description of an entry."
  [{:keys [exception message data]}]
  (str (when exception (str (.getSimpleName (class exception)) ": "))
       (or message (when (some? data) (pr-str data)) "(no details)")))
