(ns bucket.error.print
  "Error entries as the text bucket.error/handle and spill print, and how
   their file is named; exiting on errors."
  (:require [bucket.error.entry :as entry]
            [bucket.export :as export]
            [util.output :as output]
            [bucket.error.protocol :as protocol]
            [bucket.log.secret :as secret]
            [clojure.string :as str]))

(defn check-error-exit!
  "Throw unless `status` is nil or an exit status, 0 to 255."
  [op status]
  (when-not (or (nil? status) (and (int? status) (<= 0 status 255)))
    (throw (ex-info (str op ": :error-exit must be an exit status from 0 to 255, or nil to keep running, got "
                         (pr-str status))
                    {:op op :error-exit status})))
  status)

(defn exit!
  "End the process with `status`; nil does nothing. For a bucket that has errors."
  [status]
  (when status
    (println (str "exit with status " status))
    (System/exit status)))

(defn- detail-lines
  "The indented lines under an error's heading: where it came from, its
   cause, its data and ex-data (redacted), and its stack trace."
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
  "The first line of error `i` (0-based) of `n`: its number, its kind when it
   has one, and its description: \"error 1/2 (thrown): ExceptionInfo: boom\"."
  [n i e]
  (str "error " (inc i) "/" n
       (when-let [kind (:kind e)]
         (str " (" (name kind) ")"))
       ": " (entry/describe e)))

(defn- error-text
  "One error as text: its heading and its detail lines."
  [n i e]
  (->> (detail-lines e)
       (cons (heading n i e))
       (str/join "\n")))

(defn errors-text
  "Human-readable text for a vector of error entries, or nil when empty."
  [errors]
  (when (seq errors)
    (->> errors
         (map-indexed (partial error-text (count errors)))
         (str/join "\n"))))

(defn text
  "What is printed for the errors of `sink` in `error-format`: :text (the
   human-readable report), or a structured format of bucket.export (JSON
   lines); nil when there are no errors."
  [sink error-format]
  (if (= :text error-format)
    (errors-text (protocol/-current-errors sink))
    (some->> (export/errors sink error-format)
             export/lines
             seq
             (str/join "\n"))))

(defn- file-naming
  "How the errors' file is named in `error-format`: <name>.err for :text,
   <name>-errors.jsonl for JSON lines, which may share a directory with the
   logs' JSON lines. :type names the file when there is no name."
  [name error-format]
  (if (= :text error-format)
    {:base name :type "error" :ext "err"}
    {:base (output/labeled-name name "errors") :type "errors" :ext "jsonl"}))

(defn naming
  "How the file of `sink`'s errors in `error-format` is named and written (see
   util.output/print-part!): ./errors, or out/<bucket-name> for a named
   bucket; the text ends with a newline."
  [sink name error-format]
  (merge {:bucket-name (output/sink-name sink)
          :default-dir "errors"
          :file-text (fn [text] (str text "\n"))}
         (file-naming name error-format)))
