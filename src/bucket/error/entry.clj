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
  (:require [bucket.types :refer [ErrorEntry ErrorSink ErrorValue Errors Thrown]]
            [bucket.opts :as opts]
            [bucket.util.entries :as entries]
            [bucket.log.secret :as secret]
            [clojure.stacktrace :as st]
            [clojure.string :as str]))

(defn hiding
  "`entry` with `strings` (revealed secrets) hidden from :message and :data, and kept for its exception (::scrub)."
  {:malli/schema [:=> [:cat ErrorEntry [:set :string]] ErrorEntry]}
  [entry strings]
  (if (empty? strings)
    entry
    (cond-> entry
      (string? (:message entry)) (update :message (partial secret/scrub-with strings))
      (contains? entry :data) (update :data (partial secret/scrub-data strings))
      (:exception entry) (assoc ::scrub (secret/mark strings)))))

(defn- scrubbed
  "A new entry with the currently revealed secrets hidden."
  {:malli/schema [:=> [:cat ErrorEntry] ErrorEntry]}
  [entry]
  (hiding entry secret/*revealed*))

(def kinds
  "The kinds of error entry (see the namespace doc)."
  #{:reported :thrown :invalid :misuse})

(defn- unknown-kind-error
  "The ex-info thrown for an entry whose :kind isn't one of `kinds`."
  {:malli/schema [:=> [:cat :any] Thrown]}
  [kind]
  (ex-info (str "error entry: :kind must be one of :reported, :thrown, :invalid or :misuse, got "
                (pr-str kind))
           {:kind kind}))

(defn- with-kind
  "Map `m` with its :kind checked, or :reported when it has none."
  {:malli/schema [:=> [:cat :map] ErrorEntry]}
  [m]
  (cond
    (not (contains? m :kind)) (assoc m :kind :reported)
    (contains? kinds (:kind m)) m
    :else (throw (unknown-kind-error (:kind m)))))

(defn make
  "One error value as an entry map (see the namespace doc)."
  {:malli/schema [:=> [:cat ErrorValue] ErrorEntry]}
  [x]
  (scrubbed
   (cond
     (instance? Throwable x) {:kind :reported :exception x :message (ex-message x)}
     (string? x) {:kind :reported :message x}
     (map? x) (with-kind x)
     (nil? x) {:kind :reported}
     :else {:kind :reported :data x})))

(def invalid-key
  "The ex-data key marking an exception as invalid data: (ex-info msg {:bucket.error/invalid true})."
  :bucket.error/invalid)

(defn- cause-chain
  "`t` followed by its causes, outermost first."
  {:malli/schema [:=> [:cat Thrown] [:sequential Thrown]]}
  [t]
  (->> t
       (iterate ex-cause)
       (take-while some?)))

(defn- marked?
  "True when the ex-data of `t` itself has :bucket.error/invalid true."
  {:malli/schema [:=> [:cat Thrown] :boolean]}
  [t]
  (true? (get (ex-data t) invalid-key)))

(defn marked-invalid?
  "Is `t`, or one of its causes, marked as invalid data? A rethrown wrapper still is."
  {:malli/schema [:=> [:cat Thrown] :boolean]}
  [t]
  (->> t
       cause-chain
       (some marked?)
       boolean))

(defn caught
  "The entry for exception `t` caught inside a step: :invalid when marked, else :thrown."
  {:malli/schema [:=> [:cat Thrown] ErrorEntry]}
  [t]
  {:kind (if (marked-invalid? t) :invalid :thrown)
   :exception t
   :message (ex-message t)})

(defn invalid
  "The entry for a value that failed a check: `message`, and `data` saying why."
  {:malli/schema [:=> [:cat [:maybe :string] :any] ErrorEntry]}
  [message data]
  (cond-> {:kind :invalid :message message}
    (some? data) (assoc :data data)))

(defn misuse
  "The entry for a mistake in how bucket was called, e.g. a step returning a non-bucket."
  {:malli/schema [:=> [:cat :string] ErrorEntry]}
  [message]
  {:kind :misuse :message message})

(defn reported?
  "True when `entry` is a failure your code reported."
  {:malli/schema [:=> [:cat ErrorEntry] :boolean]}
  [entry]
  (= :reported (:kind entry)))

(defn thrown?
  "True when `entry` is an exception bucket caught (see `caught`)."
  {:malli/schema [:=> [:cat ErrorEntry] :boolean]}
  [entry]
  (= :thrown (:kind entry)))

(defn invalid?
  "True when `entry` is a value that failed validation (see `invalid`)."
  {:malli/schema [:=> [:cat ErrorEntry] :boolean]}
  [entry]
  (= :invalid (:kind entry)))

(defn misuse?
  "True when `entry` is bucket reporting a mistake in how it was called."
  {:malli/schema [:=> [:cat ErrorEntry] :boolean]}
  [entry]
  (= :misuse (:kind entry)))

(defn hidden-strings
  "The strings `entry` hides (see ::scrub), a set."
  {:malli/schema [:=> [:cat ErrorEntry] [:set :string]]}
  [entry]
  (let [sc (::scrub entry)]
    (if (secret/secret? sc) @sc #{})))

(defn scrub-text
  "Text about `entry`'s exception with its hidden strings and likely secrets redacted."
  {:malli/schema [:=> [:cat ErrorEntry [:maybe :string]] [:maybe :string]]}
  [entry s]
  (some->> s
           (secret/scrub-with (hidden-strings entry))
           secret/hide-secret-text))

(defn printable
  "`entry` ready to print whole: when it hides strings, its exception becomes
   {:class :message}, since printing the exception would show them."
  {:malli/schema [:=> [:cat ErrorEntry] :map]}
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
  "The message of `t` (the entry's exception or a cause), its hidden strings replaced."
  {:malli/schema [:=> [:cat ErrorEntry Thrown] [:maybe :string]]}
  [entry t]
  (scrub-text entry (ex-message t)))

(defn exception-data
  "The ex-data of `t` (the entry's exception or a cause), its hidden strings replaced."
  {:malli/schema [:=> [:cat ErrorEntry Thrown] :any]}
  [entry t]
  (secret/scrub-data (hidden-strings entry) (ex-data t)))

(defn not-a-vector-error
  "The ex-info thrown when :errors isn't a vector: names the type given, and
   the function `fn-name` when given."
  {:malli/schema [:function
                 [:=> [:cat :any] Thrown]
                 [:=> [:cat [:maybe :string] :any] Thrown]]}
  ([errors] (not-a-vector-error nil errors))
  ([fn-name errors]
   (ex-info (str (when fn-name (str fn-name ": "))
                 ":errors must be a vector of errors, got " (opts/type-name errors)
                 "; wrap a single error in a vector: [x]")
            {:errors (opts/type-name errors)})))

(defn normalize
  "An :errors value (nil or sequential) as a vector of entries; anything else throws."
  {:malli/schema [:=> [:cat :any] Errors]}
  [errors]
  (cond
    (nil? errors) []
    (sequential? errors) (mapv make errors)
    :else (throw (not-a-vector-error errors))))

(defn errors-of
  "The normalized error entries of `sink`: errors, a bucket, or nil."
  {:malli/schema [:=> [:cat ErrorSink] Errors]}
  [sink]
  (normalize (entries/of :errors sink)))

(defn check-max-frames!
  "Throw unless `max-frames` is a whole number, or :all (every frame)."
  {:malli/schema [:=> [:cat :string :any] :nil]}
  [op max-frames]
  (when-not (or (= :all max-frames) (nat-int? max-frames))
    (throw (ex-info (str op ": :max-frames must be a whole number, or :all for every frame, got "
                         (opts/shown-value max-frames))
                    {:option :max-frames :value (opts/shown-value max-frames)}))))

(defn limit-frames
  "`entry`, printing at most `max-frames` of its stack trace (nil: all); its exception is unchanged."
  {:malli/schema [:=> [:cat [:maybe nat-int?] ErrorEntry] ErrorEntry]}
  [max-frames entry]
  (if (nil? max-frames)
    (dissoc entry ::max-frames)
    (assoc entry ::max-frames max-frames)))

(defn- frames-cut?
  "Does `max-frames` leave out some of the `frames` of a stack trace?"
  {:malli/schema [:=> [:cat [:maybe nat-int?] nat-int?] :boolean]}
  [max-frames frames]
  (and (some? max-frames)
       (< max-frames frames)))

(defn- stack-text
  "The stack trace of `exception`: every frame, or `max-frames` and a count of the rest."
  {:malli/schema [:=> [:cat Thrown [:maybe nat-int?]] :string]}
  [exception max-frames]
  (let [frames (count (.getStackTrace ^Throwable exception))]
    (if (frames-cut? max-frames frames)
      (str (with-out-str (st/print-stack-trace exception max-frames))
           "    ... " (- frames max-frames) " more frames\n")
      (with-out-str (st/print-stack-trace exception)))))

(defn stacktrace
  "Stack trace text for an entry's exception, or nil, as `limit-frames` allows."
  {:malli/schema [:=> [:cat ErrorEntry] [:maybe :string]]}
  [{:keys [exception] :as entry}]
  (when exception
    (->> (stack-text exception (::max-frames entry))
         (scrub-text entry))))

(defn describe
  "One-line description of an entry."
  {:malli/schema [:=> [:cat ErrorEntry] :string]}
  [{:keys [exception message data]}]
  (str (when exception
         (str (-> exception
                  class
                  .getSimpleName)
              ": "))
       (or message (when (some? data) (pr-str data)) "(no details)")))

(defn describe-all
  "One line describing `errors`, joined with \"; \"."
  {:malli/schema [:=> [:cat [:sequential ErrorValue]] :string]}
  [errors]
  (->> errors
       (map make)
       (map describe)
       (str/join "; ")))
