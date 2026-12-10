(ns bucket.error.print
  "Rendering error entries as text, to stdout or an .err file. bucket.error/handle
   is the public front door."
  (:require [util.format :as format]
            [bucket.error.entry :as entry]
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

(defn- error-text
  "One error as text: \"error i/n: <description>\" and its detail lines."
  [n i e]
  (->> (detail-lines e)
       (cons (str "error " (inc i) "/" n ": " (entry/describe e)))
       (str/join "\n")))

(defn errors-text
  "Human-readable text for a vector of error entries, or nil when empty."
  [errors]
  (when (seq errors)
    (->> errors
         (map-indexed (partial error-text (count errors)))
         (str/join "\n"))))

(defn ->stdout
  "Print the errors of a sink (error vector or bucket) to stdout."
  [sink]
  (when-let [text (errors-text (protocol/-current-errors sink))]
    (println text)))

(defn ->file
  "Write the errors of a sink (error vector or bucket) to a file.

   Args:
   - sink: error vector or bucket
   - dir: optional output directory (defaults to ./errors, or out/<bucket-name> for a named bucket)
   - name: optional base filename (without extension)
   - timestamp?: boolean, whether to prepend timestamp to filename (default: true)

   Returns the sink unchanged."
  [sink & {:keys [dir name timestamp?]
           :or {timestamp? true}}]
  (let [errors (protocol/-current-errors sink)]
    (when (seq errors)
      (let [bucket-name (when (map? sink) (:name sink))
            chosen-dir (or dir (if bucket-name (str "out/" bucket-name) "errors"))
            filename (format/filename name :timestamp? timestamp? :type "error" :ext "err")]
        (.mkdirs (io/file chosen-dir))
        (spit (str chosen-dir "/" filename) (str (errors-text errors) "\n"))))
    sink))
