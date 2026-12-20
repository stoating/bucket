(ns bucket.error.shape
  "Error functions: what of a bucket's errors is printed. bucket.error is the
   public front door. Whatever an error function returns, the strings its
   errors hid stay hidden (see `shown`)."
  (:require [bucket.types :refer [ErrorEntry ErrorFn ErrorKind ErrorSink ErrorStandardOptions ErrorValue MaxFrames keyword-options]]
            [bucket.core.type :as type]
            [bucket.error.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.util.entries :as entries :refer [each]]
            [bucket.opts :as opts]))


(defn without
  "An error function leaving out the errors of `kinds`: (without :misuse)."
  {:malli/schema [:=> [:cat [:* ErrorKind]] ErrorFn]}
  [& left-out]
  (entries/without "error/without" (sort entry/kinds) left-out))

(defn- frames-of
  {:malli/schema [:=> [:cat :string :any] ErrorFn]}
 
  [op max-frames]
  (entry/check-max-frames! op max-frames)
  (let [limit (when-not (= :all max-frames) max-frames)]
    (each (partial entry/limit-frames limit))))

(defn frames
  "bucket.error/frames: at most `max-frames` frames of each stack trace (:all for every frame)."
  {:malli/schema [:=> [:cat MaxFrames] ErrorFn]}
  [max-frames]
  (frames-of "error/frames" max-frames))

(def default-max-frames
  "Frames of each stack trace the standard error function prints."
  5)

(def ^:private standard-keys
  #{:max-frames})

(defn standard
  "bucket.error/standard: each error with at most :max-frames frames (default 5)."
  {:malli/schema [:=> [:cat (keyword-options ErrorStandardOptions)] ErrorFn]}
  [& options]
  (let [{:keys [max-frames] :or {max-frames default-max-frames} :as given}
        (opts/keyword-args "error/standard" options)]
    (opts/check! "error/standard" standard-keys given)
    (frames-of "error/standard" max-frames)))

(def default-error-fn
  "The error function used when none is given: (standard)."
  (standard))

(defn check-error-fn!
  "Throw unless :error-fn is nil or a function."
  {:malli/schema [:=> [:cat :string :any] :any]}
  [op error-fn]
  (when-not (or (nil? error-fn) (ifn? error-fn))
    (throw (ex-info (str op ": :error-fn must be a function of the error entries, got "
                         (type/type-name error-fn))
                    {:option :error-fn})))
  error-fn)

(defn- kept-hidden
  "`error`, returned by an error function, with `hidden` hidden again and
   likely secrets redacted: whatever the function changed, it can't show them."
  {:malli/schema [:=> [:cat [:set :string] ErrorValue] ErrorEntry]}
  [hidden error]
  (let [made (entry/hiding (entry/make error) hidden)]
    (cond-> made
      (string? (:message made)) (update :message secret/hide-secret-text))))

(defn shown
  "`sink` with its errors as `error-fn` (default `default-error-fn`) shows them, secrets still hidden."
  {:malli/schema [:=> [:cat [:maybe ErrorFn] ErrorSink] ErrorSink]}
  [error-fn sink]
  (let [show (or error-fn default-error-fn)
        errors (entry/errors-of sink)
        hidden (into #{} (mapcat entry/hidden-strings) errors)
        printed (mapv (partial kept-hidden hidden) (show errors))]
    (if (map? sink)
      (assoc sink :errors printed)
      printed)))
