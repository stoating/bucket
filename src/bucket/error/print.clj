(ns bucket.error.print
  (:require [bin.format :as format]
            [bucket.error.entry :as entry]
            [bucket.error.protocol :as protocol]
            [bucket.log.secret :as secret]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(defn errors-text
  "Human-readable text for a vector of error entries, or nil when empty."
  [errors]
  (when (seq errors)
    (let [n (count errors)]
      (str/join
       "\n"
       (map-indexed
        (fn [i {:keys [exception message data bucket] :as e}]
          (str/join
           "\n"
           (cond-> [(str "error " (inc i) "/" n ": " (entry/describe e))]
             bucket (conj (str "  from bucket: " bucket))
             (and exception (ex-cause exception)) (conj (str "  cause: " (entry/exception-message e (ex-cause exception))))
             (and (some? data) message) (conj (str "  data: " (pr-str (secret/redact data))))
             (and exception (seq (ex-data exception))) (conj (str "  ex-data: " (pr-str (secret/redact (entry/exception-data e exception)))))
             exception (conj (str "  stacktrace:\n" (str/trimr (entry/stacktrace e)))))))
        errors)))))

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
