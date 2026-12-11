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
            [clojure.stacktrace :as st]
            [clojure.string :as str]))

(defn- scrubbed
  "Hide the currently revealed secrets in a new entry."
  [entry]
  (let [revealed secret/*revealed*]
    (if (empty? revealed)
      entry
      (cond-> entry
        (string? (:message entry)) (update :message (fn [message] (secret/scrub-with revealed message)))
        (contains? entry :data) (update :data (fn [data] (secret/scrub-data revealed data)))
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

(defn- scrub-strings [entry]
  (let [sc (::scrub entry)]
    (if (secret/secret? sc) @sc #{})))

(defn printable
  "`entry` ready to be printed whole: when it hides strings (see ::scrub), its
   exception is replaced by a map of class and hidden message, since printing
   the exception itself would show them."
  [entry]
  (if-let [exception (and (::scrub entry) (:exception entry))]
    (-> entry
        (dissoc ::scrub)
        (assoc :exception {:class (-> exception
                                      class
                                      .getName)
                           :message (->> exception
                                         ex-message
                                         (secret/scrub-with (scrub-strings entry)))}))
    (dissoc entry ::scrub)))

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

(defn- not-a-vector-error
  "The ex-info thrown when :errors isn't a vector: names the type given."
  [errors]
  (let [type-name (-> errors
                      class
                      .getName)]
    (ex-info (str ":errors must be a vector of errors, got " type-name
                  "; wrap a single error in a vector: [x]")
             {:errors errors})))

(defn normalize
  "Normalize an :errors value into a vector of entries.

   Accepts nil (no errors) or a sequential collection. Anything else is a
   mistake (e.g. a bare exception instead of [exception]) and throws."
  [errors]
  (cond
    (nil? errors) []
    (sequential? errors) (mapv make errors)
    :else (throw (not-a-vector-error errors))))

(defn stacktrace
  "Stack trace text for an entry's exception, or nil."
  [{:keys [exception] :as entry}]
  (when exception
    (->> (st/print-stack-trace exception)
         with-out-str
         (scrub-text entry))))

(defn describe
  "One-line description of an entry."
  [{:keys [exception message data]}]
  (str (when exception
         (str (-> exception
                  class
                  .getSimpleName)
              ": "))
       (or message (when (some? data) (pr-str data)) "(no details)")))

(defn describe-all
  "One line describing `errors` (entries or anything `make` takes), joined
   with \"; \"."
  [errors]
  (->> errors
       (map make)
       (map describe)
       (str/join "; ")))
