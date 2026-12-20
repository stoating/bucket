(ns bucket.error
  "Error handling helpers for Bucket processing.

   A bucket's :errors is a vector of entries (see bucket.error.entry); the
   bucket has failed when it is non-empty. Each entry's :kind says where it
   came from: :reported, :thrown, :invalid or :misuse. `reported?`,
   `thrown?`, `invalid?` and `misuse?` test one entry, for bucket/recover's
   :recover-if and bucket/pass's :continue-if.

   What is printed of the errors is chosen by an error function (`standard`
   and its parts, see bucket.error.shape), handle's and spill's :error-fn."
  (:require [bucket.types :refer [ErrorEntry ErrorFn ErrorKind ErrorSink ErrorStandardOptions ErrorValue HandleOptions MaxFrames keyword-options]]
            [bucket.opts :as opts]
            [bucket.error.entry :as entry]
            [bucket.error.print :as print]
            [bucket.error.shape :as shape]
            [bucket.export :as export]
            [bucket.util.entries :as entries]
            [bucket.util.output :as output]))

(defn handle
  "Report the errors of a sink (error vector or bucket) and optionally exit.

   Args:
   - sink: error vector or bucket
   - out: :none, :stdout, :file, or :both (default :both)
   - dir, name, timestamp?: file options, see bucket.error.print/->file
   - error-exit: when there are errors, end the process with System/exit and
     this status (0 to 255); nil (default) keeps running. Only in scripts,
     never in a REPL
   - format: :text (default) the human-readable report | :json-lines | :ecs |
     :otel, the structured formats of bucket.export (files get the .jsonl
     extension)
   - error-fn: an error function, (fn [errors] errors-to-print): what of
     the errors is printed, in every format (default (standard): at most 5
     frames of each stack trace). Secrets the errors hide stay hidden
     whatever it returns. Leaving every error out prints nothing;
     :error-exit still applies"
  {:malli/schema [:=> [:cat ErrorSink (keyword-options HandleOptions)] :nil]}
  [sink & args]
  (let [{:keys [error-exit format error-fn] :or {format :text} :as options} (opts/keyword-args "error/handle" args)]
    (output/check-options! "error/handle" #{:error-exit :format :error-fn} options)
    (print/check-error-exit! "error/handle" error-exit)
    (export/check-format! "error/handle" format :text)
    (some->> error-fn (opts/check-fn! "error/handle" :error-fn "the error entries"))
    (when (seq (entry/errors-of sink))
      (let [shown (shape/shown error-fn sink)]
        (output/print-part! (print/text shown format) options (print/naming shown (:name options) format)))
      (print/exit! error-exit))))

(defn standard
  "The standard error function: each error with at most :max-frames frames
   of its stack trace printed (default 5; :all for every frame). Example:
   (spill b :error-fn (error/standard :max-frames :all))."
  {:malli/schema [:=> [:cat (keyword-options ErrorStandardOptions)] ErrorFn]}
  [& options]
  (apply shape/standard options))

(defn pipeline
  "One error function from `parts`, run left to right:
   (error/pipeline (error/without :misuse) (error/standard))."
  {:malli/schema [:=> [:cat [:* ErrorFn]] ErrorFn]}
  [& parts]
  (apply entries/pipeline parts))

(defn each
  "An error function from `f`, a function of one error entry returning the
   entry to print, or nil to leave it out."
  {:malli/schema [:=> [:cat [:=> [:cat ErrorEntry] [:maybe ErrorValue]]] ErrorFn]}
  [f]
  (entries/each f))

(defn without
  "An error function leaving out the errors of `kinds` (:reported, :thrown,
   :invalid, :misuse)."
  {:malli/schema [:=> [:cat [:* ErrorKind]] ErrorFn]}
  [& kinds]
  (apply shape/without kinds))

(defn frames
  "An error function printing at most `max-frames` frames of each stack
   trace, or every frame for :all."
  {:malli/schema [:=> [:cat MaxFrames] ErrorFn]}
  [max-frames]
  (shape/frames max-frames))

(defn ?
  "True when the sink (error vector or bucket) has any errors."
  {:malli/schema [:=> [:cat ErrorSink] :boolean]}
  [sink]
  (->> sink
       entry/errors-of
       seq
       boolean))

(defn reported?
  "True when the error `entry` is a failure your code reported: a message,
   a map or data given to grab's :errors or to fail. Its :kind is :reported."
  {:malli/schema [:=> [:cat ErrorEntry] :boolean]}
  [entry]
  (entry/reported? entry))

(defn thrown?
  "True when the error `entry` is an exception thrown inside a step and
   caught by bucket. Its :kind is :thrown."
  {:malli/schema [:=> [:cat ErrorEntry] :boolean]}
  [entry]
  (entry/thrown? entry))

(defn invalid?
  "True when the error `entry` is a value that failed validation: a
   bucket/check that said no, or a caught exception whose ex-data has
   :bucket.error/invalid true. Its :kind is :invalid."
  {:malli/schema [:=> [:cat ErrorEntry] :boolean]}
  [entry]
  (entry/invalid? entry))

(defn misuse?
  "True when the error `entry` is bucket reporting a mistake in how it was
   called, such as a step returning a plain value instead of a bucket. Its
   :kind is :misuse."
  {:malli/schema [:=> [:cat ErrorEntry] :boolean]}
  [entry]
  (entry/misuse? entry))
