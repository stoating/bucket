(ns bucket.error.shape
  "Error functions: what of a bucket's errors is printed. bucket.error is the
   public front door.

   An error function takes a vector of error entries (see
   bucket.error.entry) and returns the entries to print. spill and
   bucket.error/handle run one on the errors before printing them, in every
   format (`standard` unless given another); the bucket itself keeps every
   error, and whether it failed doesn't change.

   Whatever an error function returns, the strings its errors hide (secrets
   revealed when they were made) stay hidden, and secret-looking text in
   messages is redacted: see `shown`.

   `standard` is the part `frames`; build your own from it, `without` and
   `each`, joined by `pipeline`."
  (:require [bucket.core.type :as type]
            [bucket.error.entry :as entry]
            [bucket.error.protocol :as protocol]
            [bucket.log.secret :as secret]
            [util.opts :as opts]))

;;; putting parts together

(defn pipeline
  "One error function from `parts` (error functions), run left to right."
  [& parts]
  (fn [errors]
    (reduce (fn [shown part] (part shown)) (vec errors) parts)))

(defn each
  "An error function from `f`, a function of one entry returning the entry
   to print, or nil to leave it out."
  [f]
  (fn [errors]
    (into [] (keep f) errors)))

;;; the parts

(defn without
  "An error function leaving out the errors of `kinds`: (without :misuse)."
  [& left-out]
  (doseq [kind left-out]
    (opts/check-choice! "error/without" :kind (sort entry/kinds) kind))
  (let [left-out? (set left-out)]
    (each (fn [error]
            (when-not (left-out? (:kind error)) error)))))

(defn- frames-of
  [op max-frames]
  (entry/check-max-frames! op max-frames)
  (let [limit (when-not (= :all max-frames) max-frames)]
    (each (partial entry/limit-frames limit))))

(defn frames
  "An error function printing at most `max-frames` frames of each stack
   trace (the rest becomes one line, \"... N more frames\"), or every frame
   for :all."
  [max-frames]
  (frames-of "error/frames" max-frames))

;;; the standard error function

(def default-max-frames
  "Frames of each stack trace the standard error function prints."
  5)

(def ^:private standard-keys
  #{:max-frames})

(defn standard
  "The standard error function: each error with at most :max-frames frames
   of its stack trace (default 5; :all for every frame)."
  [& options]
  (let [{:keys [max-frames] :or {max-frames default-max-frames} :as given}
        (opts/keyword-args "error/standard" options)]
    (opts/check! "error/standard" standard-keys given)
    (frames-of "error/standard" max-frames)))

(def default-error-fn
  "The error function used when none is given: (standard)."
  (standard))

(defn check-error-fn!
  "Throw unless `error-fn`, an :error-fn option of `op`, is nil or a
   function."
  [op error-fn]
  (when-not (or (nil? error-fn) (ifn? error-fn))
    (throw (ex-info (str op ": :error-fn must be a function of the error entries, got "
                         (type/type-name error-fn))
                    {:option :error-fn})))
  error-fn)

;;; what is printed

(defn- kept-hidden
  "`error`, returned by an error function, with the strings `hidden` (those
   the errors given to it hid) hidden again and secret-looking text in its
   message redacted: whatever the error function changed, it can't show
   them."
  [hidden error]
  (let [made (entry/make error)]
    (cond-> made
      (seq hidden) (assoc ::entry/scrub (secret/mark hidden))
      (string? (:message made)) (update :message (fn [message]
                                                   (->> message
                                                        (secret/scrub-with hidden)
                                                        secret/hide-secret-text)))
      (contains? made :data) (update :data (partial secret/scrub-data hidden)))))

(defn shown
  "`sink` (an error vector or a bucket) with its errors as `error-fn` shows
   them (`default-error-fn` when nil), still hiding their secrets (see
   `kept-hidden`)."
  [error-fn sink]
  (let [show (or error-fn default-error-fn)
        errors (protocol/-current-errors sink)
        hidden (into #{} (mapcat entry/hidden-strings) errors)
        printed (mapv (partial kept-hidden hidden) (show errors))]
    (if (map? sink)
      (assoc sink :errors printed)
      printed)))
