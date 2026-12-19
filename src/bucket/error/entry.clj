(ns bucket.error.entry
  "Error entries. A bucket's :errors is a vector of entries; the bucket has
   failed when the vector is non-empty, whatever the entries contain.

   Every entry is normalized to a map with a :kind saying where it came from:
   - Throwable  -> {:kind :reported :exception e :message (ex-message e)}
   - string     -> {:kind :reported :message s}
   - map        -> kept as is, with :kind :reported added when it has none
   - nil        -> {:kind :reported}  (an error with no details is still an error)
   - other      -> {:kind :reported :data x}

   The kinds:
   - :reported  a failure your code reported: a message, a map, some data, or
                an exception it put in :errors itself
   - :thrown    an exception thrown inside a step and caught by bucket; only
                bucket makes these (see `caught`)
   - :invalid   a value that failed validation: a bucket/check that said no
                (see `invalid`), or a caught exception whose ex-data (or a
                cause's) has :bucket.error/invalid true (see `marked-invalid?`)
   - :misuse    bucket itself reports a mistake in how it was called, such as a
                step returning a plain value instead of a bucket (see `misuse`)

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

(defn hiding
  "`entry` with the `strings` (revealed secrets) hidden from its :message and
   :data, and kept with it, marked, for the text of its exception (::scrub)."
  [entry strings]
  (if (empty? strings)
    entry
    (cond-> entry
      (string? (:message entry)) (update :message (partial secret/scrub-with strings))
      (contains? entry :data) (update :data (partial secret/scrub-data strings))
      (:exception entry) (assoc ::scrub (secret/mark strings)))))

(defn- scrubbed
  "A new entry with the currently revealed secrets hidden."
  [entry]
  (hiding entry secret/*revealed*))

(def kinds
  "The kinds of error entry (see the namespace doc)."
  #{:reported :thrown :invalid :misuse})

(defn- unknown-kind-error
  "The ex-info thrown for an entry whose :kind isn't one of `kinds`."
  [kind]
  (ex-info (str "error entry: :kind must be one of :reported, :thrown, :invalid or :misuse, got "
                (pr-str kind))
           {:kind kind}))

(defn- with-kind
  "The entry map `m` with its :kind: kept when given (and checked), else
   :reported."
  [m]
  (cond
    (not (contains? m :kind)) (assoc m :kind :reported)
    (contains? kinds (:kind m)) m
    :else (throw (unknown-kind-error (:kind m)))))

(defn make
  "Normalize one error value into an entry map (see namespace doc). Throws
   when a map has a :kind that isn't one of `kinds`."
  [x]
  (scrubbed
   (cond
     (instance? Throwable x) {:kind :reported :exception x :message (ex-message x)}
     (string? x) {:kind :reported :message x}
     (map? x) (with-kind x)
     (nil? x) {:kind :reported}
     :else {:kind :reported :data x})))

(def invalid-key
  "The ex-data key that marks an exception as invalid data: code that throws
   (ex-info msg {:bucket.error/invalid true ...}) is saying the value was bad."
  :bucket.error/invalid)

(defn- cause-chain
  "`t` followed by its causes, outermost first."
  [t]
  (->> t
       (iterate ex-cause)
       (take-while some?)))

(defn- marked?
  "True when the ex-data of `t` itself has :bucket.error/invalid true."
  [t]
  (true? (get (ex-data t) invalid-key)))

(defn marked-invalid?
  "True when `t`, or one of its causes, is marked as invalid data (see
   `invalid-key`): code that catches such an exception and rethrows it
   wrapped is still reporting invalid data."
  [t]
  (->> t
       cause-chain
       (some marked?)
       boolean))

(defn caught
  "The entry for `t`, an exception thrown inside a step that bucket caught:
   :invalid when it is marked as invalid data (see `marked-invalid?`), else
   :thrown."
  [t]
  {:kind (if (marked-invalid? t) :invalid :thrown)
   :exception t
   :message (ex-message t)})

(defn invalid
  "The entry for a value that failed a check: `message` says which, `data`
   (when not nil) explains why."
  [message data]
  (cond-> {:kind :invalid :message message}
    (some? data) (assoc :data data)))

(defn misuse
  "The entry for a mistake in how bucket was called, which bucket reports
   as an error rather than throwing: a step returning a non-bucket, say."
  [message]
  {:kind :misuse :message message})

(defn reported?
  "True when `entry` is a failure your code reported."
  [entry]
  (= :reported (:kind entry)))

(defn thrown?
  "True when `entry` is an exception bucket caught (see `caught`)."
  [entry]
  (= :thrown (:kind entry)))

(defn invalid?
  "True when `entry` is a value that failed validation (see `invalid`)."
  [entry]
  (= :invalid (:kind entry)))

(defn misuse?
  "True when `entry` is bucket reporting a mistake in how it was called."
  [entry]
  (= :misuse (:kind entry)))

(defn hidden-strings
  "The strings `entry` hides (see ::scrub), a set."
  [entry]
  (let [sc (::scrub entry)]
    (if (secret/secret? sc) @sc #{})))

(defn scrub-text
  "Text about `entry`'s exception with the entry's hidden strings replaced,
   and what looks like a secret in it redacted (see
   bucket.log.secret/hide-secret-text)."
  [entry s]
  (some->> s
           (secret/scrub-with (hidden-strings entry))
           secret/hide-secret-text))

(defn printable
  "`entry` ready to be printed whole: when it hides strings (see ::scrub), its
   exception is replaced by a map of class and hidden message, since printing
   the exception itself would show them."
  [entry]
  (if-let [exception (and (::scrub entry) (:exception entry))]
    (-> entry
        (dissoc ::scrub ::max-frames)
        (assoc :exception {:class (-> exception
                                      class
                                      .getName)
                           :message (->> exception
                                         ex-message
                                         (scrub-text entry))}))
    (dissoc entry ::scrub ::max-frames)))

(defn exception-message
  "The message of `t` (the entry's exception or one of its causes), with the
   entry's hidden strings replaced."
  [entry t]
  (scrub-text entry (ex-message t)))

(defn exception-data
  "The ex-data of `t` (the entry's exception or one of its causes), with the
   entry's hidden strings replaced."
  [entry t]
  (secret/scrub-data (hidden-strings entry) (ex-data t)))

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

(defn errors-of
  "The error entries of `sink`, normalized: an error vector or seq, a bucket
   (any map with :errors), or nil."
  [sink]
  (normalize (if (map? sink) (:errors sink) sink)))

(defn check-max-frames!
  "Throw unless `max-frames` is a whole number, or :all (every frame)."
  [op max-frames]
  (when-not (or (= :all max-frames) (nat-int? max-frames))
    (throw (ex-info (str op ": :max-frames must be a whole number, or :all for every frame, got "
                         (pr-str max-frames))
                    {:option :max-frames :value max-frames}))))

(defn limit-frames
  "`entry`, printing at most `max-frames` frames of its exception's stack
   trace wherever it is printed or exported (see `stacktrace`); nil prints
   every frame. The entry keeps its exception unchanged."
  [max-frames entry]
  (if (nil? max-frames)
    (dissoc entry ::max-frames)
    (assoc entry ::max-frames max-frames)))

(defn- frames-cut?
  "Does `max-frames` leave out some of the `frames` of a stack trace?"
  [max-frames frames]
  (and (some? max-frames)
       (< max-frames frames)))

(defn- stack-text
  "The printed stack trace of `exception`: every frame, or the first
   `max-frames` and a line counting the rest."
  [exception max-frames]
  (let [frames (count (.getStackTrace ^Throwable exception))]
    (if (frames-cut? max-frames frames)
      (str (with-out-str (st/print-stack-trace exception max-frames))
           "    ... " (- frames max-frames) " more frames\n")
      (with-out-str (st/print-stack-trace exception)))))

(defn stacktrace
  "Stack trace text for an entry's exception, or nil: every frame, or as
   many as `limit-frames` allows."
  [{:keys [exception] :as entry}]
  (when exception
    (->> (stack-text exception (::max-frames entry))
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
