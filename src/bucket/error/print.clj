(ns bucket.error.print
  "Error entries as the text bucket.error/handle and spill print, and how their file is named."
  (:require [bucket.types :refer [ErrorEntry ErrorSink ExitStatus Format]]
            [bucket.error.entry :as entry]
            [bucket.export :as export]
            [bucket.util.output :as output]
            [bucket.log.secret :as secret]
            [clojure.string :as str]))

(defn check-error-exit!
  "Throw unless `status` is nil or an exit status, 0 to 255."
  {:malli/schema [:=> [:cat :string :any] :any]}
  [op status]
  (when-not (or (nil? status) (and (int? status) (<= 0 status 255)))
    (throw (ex-info (str op ": :error-exit must be an exit status from 0 to 255, or nil to keep running, got "
                         (pr-str status))
                    {:op op :error-exit status})))
  status)

(defn exit!
  "End the process with `status`; nil does nothing. For a bucket that has errors."
  {:malli/schema [:=> [:cat [:maybe ExitStatus]] :nil]}
  [status]
  (when status
    (println (str "exit with status " status))
    (System/exit status)))

(defn- detail-lines
  "The indented lines under an error's heading: origin, cause, data, ex-data, stack trace."
  {:malli/schema [:=> [:cat ErrorEntry] [:vector :string]]}
  [{:keys [exception message data bucket] :as e}]
  (let [cause (some-> exception
                      ex-cause)]
    (cond-> []
      bucket
      (conj (str "  from bucket: " bucket))

      cause
      (conj (str "  cause: " (entry/exception-message e cause)))

      (and (some? data) message)
      (conj (str "  data: " (-> data
                                secret/redact
                                pr-str)))

      (and exception (seq (ex-data exception)))
      (conj (str "  ex-data: " (-> (entry/exception-data e exception)
                                   secret/redact
                                   pr-str)))

      exception
      (conj (str "  stacktrace:\n" (str/trimr (entry/stacktrace e)))))))

(defn- heading
  "An error's first line: \"error 1/2 (thrown): ExceptionInfo: boom\"."
  {:malli/schema [:=> [:cat pos-int? nat-int? ErrorEntry] :string]}
  [n i e]
  (str "error " (inc i) "/" n
       (when-let [kind (:kind e)]
         (str " (" (name kind) ")"))
       ": " (entry/describe e)))

(defn- error-text
  "One error as text: its heading and its detail lines."
  {:malli/schema [:=> [:cat pos-int? nat-int? ErrorEntry] :string]}
  [n i e]
  (->> (detail-lines e)
       (cons (heading n i e))
       (str/join "\n")))

(defn errors-text
  "Human-readable text for a vector of error entries, or nil when empty."
  {:malli/schema [:=> [:cat [:sequential ErrorEntry]] [:maybe :string]]}
  [errors]
  (when (seq errors)
    (->> errors
         (map-indexed (partial error-text (count errors)))
         (str/join "\n"))))

(defn text
  "The errors of `sink` as printed in `error-format` (:text or JSON lines); nil when there are none."
  {:malli/schema [:=> [:cat ErrorSink Format] [:maybe :string]]}
  [sink error-format]
  (if (= :text error-format)
    (errors-text (entry/errors-of sink))
    (some->> (export/errors sink error-format)
             export/lines
             seq
             (str/join "\n"))))

(defn- file-naming
  "<name>.err for :text, <name>-errors.jsonl for JSON lines (which may share the logs' directory)."
  {:malli/schema [:=> [:cat [:maybe :string] Format] :map]}
  [name error-format]
  (if (= :text error-format)
    {:base name :type "error" :ext "err"}
    {:base (output/labeled-name name "errors") :type "errors" :ext "jsonl"}))

(defn naming
  "print-part!'s naming for `sink`'s errors: ./errors, or out/<bucket-name> for a named bucket."
  {:malli/schema [:=> [:cat ErrorSink [:maybe :string] Format] :map]}
  [sink name error-format]
  (merge {:bucket-name (output/sink-name sink)
          :default-dir "errors"
          :file-text (fn [text] (str text "\n"))}
         (file-naming name error-format)))
