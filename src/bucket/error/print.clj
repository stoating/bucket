(ns bucket.error.print
  "Rendering error entries as text, to stdout or an .err file. bucket.error/handle
   is the public front door."
  (:require [util.format :as format]
            [bucket.error.entry :as entry]
            [bucket.export :as export]
            [util.output :as output]
            [bucket.error.protocol :as protocol]
            [bucket.log.secret :as secret]
            [clojure.java.io :as io]
            [clojure.string :as str]))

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

(defn ->stdout
  "Print the errors of a sink (error vector or bucket) to stdout, in
   `error-format` (default :text)."
  ([sink]
   (->stdout sink :text))
  ([sink error-format]
   (when-let [printed (text sink error-format)]
     (println printed))))

(defn ->file
  "Write the errors of a sink (error vector or bucket) to a file.

   Args:
   - sink: error vector or bucket
   - dir: optional output directory (defaults to ./errors, or out/<bucket-name> for a named bucket)
   - name: optional base filename (without extension)
   - timestamp?: boolean, whether to prepend timestamp to filename (default: true)
   - format: :text (default), or a structured format of bucket.export, written
     to a .jsonl file

   Returns the sink unchanged."
  [sink & {:keys [dir name timestamp? format]
           :or {timestamp? true format :text}}]
  (when-let [printed (text sink format)]
    (let [bucket-name (when (map? sink) (:name sink))
          chosen-dir (or dir (if bucket-name (str "out/" bucket-name) "errors"))
          filename (if (= :text format)
                     (format/filename name :timestamp? timestamp? :type "error" :ext "err")
                     (format/filename (output/labeled-name name "errors") :timestamp? timestamp? :type "errors" :ext "jsonl"))]
      (.mkdirs (io/file chosen-dir))
      (spit (str chosen-dir "/" filename) (str printed "\n"))))
  sink)
